{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Cardano.Balance.Tx.E2E.BalanceSpec
Description : Transactions balanced by 'balanceTx' and accepted by a node

Each case makes a fresh user, pays the user what the case needs, balances a
partial transaction for them, signs it, submits it, and reads its outputs
back from the node's ledger.
-}
module Cardano.Balance.Tx.E2E.BalanceSpec
    ( spec
    , numberOfCases
    , Key
    , newKey
    , keyAddress
    ) where

import Cardano.Balance.Tx.Balance
    ( ChangeAddressGen (..)
    , PartialTx (..)
    , Redeemer (..)
    , StakeKeyDepositLookup (..)
    , UTxOAssumptions (..)
    , balanceTx
    , constructUTxOIndex
    )
import Cardano.Balance.Tx.E2E.Devnet
    ( Devnet
    , awaitOutputs
    , devnetPParams
    , devnetTimeTranslation
    , queryUTxO
    , submit
    )
import Cardano.Balance.Tx.Eras
    ( Conway
    )
import Cardano.Balance.Tx.Tx
    ( Tx
    , pattern PolicyId
    )
import Cardano.Crypto.DSIGN
    ( SignKeyDSIGN
    , deriveVerKeyDSIGN
    , genKeyDSIGN
    , seedSizeDSIGN
    )
import Cardano.Crypto.Seed
    ( readSeedFromSystemEntropy
    )
import Cardano.Ledger.Address
    ( Addr (..)
    )
import Cardano.Ledger.Api
    ( addrTxOutL
    , addrTxWitsL
    , bodyTxL
    , coinTxOutL
    , hashScript
    , inputsTxBodyL
    , mintTxBodyL
    , mkBasicTx
    , mkBasicTxBody
    , mkBasicTxOut
    , outputsTxBodyL
    , referenceInputsTxBodyL
    , referenceScriptTxOutL
    , scriptTxWitsL
    , valueTxOutL
    , witsTxL
    )
import Cardano.Ledger.Api.UTxO
    ( UTxO (..)
    )
import Cardano.Ledger.BaseTypes
    ( Network (..)
    , StrictMaybe (..)
    , TxIx (..)
    )
import Cardano.Ledger.Coin
    ( Coin (..)
    )
import Cardano.Ledger.Core
    ( Script
    , TxOut
    , fromNativeScript
    , txIdTx
    )
import Cardano.Ledger.Credential
    ( Credential (..)
    , StakeReference (..)
    )
import Cardano.Ledger.Hashes
    ( extractHash
    , hashAnnotated
    )
import Cardano.Ledger.Keys
    ( DSIGN
    , KeyRole (..)
    , VKey (..)
    , WitVKey (..)
    , asWitness
    , coerceKeyRole
    , hashKey
    , signedDSIGN
    )
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , MultiAsset (..)
    , PolicyID (..)
    )
import Cardano.Ledger.Plutus.Language
    ( Language (..)
    )
import Cardano.Ledger.Shelley.Scripts
    ( pattern RequireAllOf
    , pattern RequireSignature
    )
import Cardano.Ledger.TxIn
    ( TxIn (..)
    )
import Control.Lens
    ( (%~)
    , (&)
    , (.~)
    , (^.)
    )
import Control.Monad
    ( forM_
    , replicateM
    )
import Control.Monad.Trans.Except
    ( runExceptT
    )
import Data.Foldable
    ( toList
    )
import Data.Proxy
    ( Proxy (..)
    )
import Prelude
import Test.Cardano.Ledger.Alonzo.Arbitrary
    ( alwaysSucceeds
    )
import Test.Hspec
    ( Spec
    , describe
    , it
    , shouldBe
    , shouldContain
    , shouldNotBe
    , shouldSatisfy
    )

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Sequence.Strict as StrictSeq
import qualified Data.Set as Set

-- | How many cases 'spec' has. All of them must run to success.
numberOfCases :: Int
numberOfCases = 8

-- | Where the transaction finds the script it needs.
data Source
    = SpentInput
    | ReferenceInput

sourceName :: Source -> String
sourceName = \case
    SpentInput -> "a spent input"
    ReferenceInput -> "a reference input"

-- | The cases, paid for by the owner of the genesis funds.
spec :: Devnet -> Key -> Spec
spec devnet funder = describe "balanced by balanceTx, on a node, Conway" $ do
    it "a plain payment" $ do
        user <- newKey
        recipient <- newKey
        wallet <- fund devnet funder [ada user 100]
        let requested = [ada recipient 5]
        _ <- accepted devnet user [] requested $ payment wallet requested
        pure ()

    it "a payment with tokens in the change" $ do
        user <- newKey
        recipient <- newKey
        policyKey <- newKey
        let policy = allOf [policyKey]
            tokens = assets policy
        wallet <-
            mintTo devnet funder policyKey policy (tokens 10) $
                ada user 100 & valueTxOutL %~ (<> tokens 10)
        let requested = [ada recipient 5 & valueTxOutL %~ (<> tokens 4)]
        change <-
            accepted devnet user [] requested $ payment wallet requested
        sum (map (tokensOf policy . (^. valueTxOutL)) change)
            `shouldBe` 6

    forM_ [SpentInput, ReferenceInput] $ \source ->
        it
            ("a Plutus script in the reference script of " <> sourceName source)
            $ mintFromInput devnet funder source plutus [] [spend plutus]

    forM_ [SpentInput, ReferenceInput] $ \source ->
        it
            ("a native script in the reference script of " <> sourceName source)
            $ do
                -- Enough signatures that a fee which leaves them out is
                -- too low.
                keys <- replicateM 6 newKey
                mintFromInput devnet funder source (allOf keys) keys []

    it "minting with a Plutus script from the witness set" $ do
        user <- newKey
        recipient <- newKey
        wallet <- fund devnet funder [ada user 100, ada user 20]
        let tokens = assets plutus 5
            requested = [ada recipient 5 & valueTxOutL %~ (<> tokens)]
        _ <-
            accepted devnet user [] requested $
                Partial
                    { spendable = wallet
                    , named = mempty
                    , redeemed = [spend plutus]
                    , body =
                        payTo requested
                            & bodyTxL . mintTxBodyL .~ mintOf plutus 5
                            & witsTxL . scriptTxWitsL
                                .~ Map.singleton (hashScript plutus) plutus
                    }
        pure ()

    it "a transaction altered after balancing is rejected" $ do
        user <- newKey
        recipient <- newKey
        wallet <- fund devnet funder [ada user 100]
        let requested = [ada recipient 5]
        balanced <- balance devnet user (payment wallet requested)
        let altered =
                balanced
                    & bodyTxL . outputsTxBodyL %~ addToFirst (Coin 1)
        altered `shouldNotBe` balanced
        rejection <- submit devnet (sign [user] altered)
        case rejection of
            Left e -> e `shouldContain` "ValueNotConservedUTxO"
            Right () -> fail "the node accepted the altered transaction"
        -- The same inputs and signature are fine without the alteration.
        _ <- settle devnet [user] requested balanced
        pure ()
  where
    addToFirst lovelace outputs = case toList outputs of
        o : rest ->
            StrictSeq.fromList $
                (o & coinTxOutL %~ (<> lovelace)) : rest
        [] -> outputs
    plutus :: Script Conway
    plutus = alwaysSucceeds @'PlutusV2 @Conway 2

{- | Mint under a script which only one output of the user carries, naming
that output as an input to spend or to refer to.
-}
mintFromInput
    :: Devnet
    -> Key
    -> Source
    -> Script Conway
    -> [Key]
    -- ^ who signs for the script
    -> [Redeemer]
    -> IO ()
mintFromInput devnet funder source script signers scriptRedeemers = do
    user <- newKey
    recipient <- newKey
    UTxO outputs <-
        fund
            devnet
            funder
            [ ada user 100
            , ada user 20
            , ada user 10 & referenceScriptTxOutL .~ SJust script
            ]
    let (carrier, wallet) =
            Map.partition ((/= SNothing) . (^. referenceScriptTxOutL)) outputs
        carrierIn = Map.keysSet carrier
        tokens = assets script 1
        requested = [ada recipient 5 & valueTxOutL %~ (<> tokens)]
        naming = case source of
            SpentInput -> inputsTxBodyL .~ carrierIn
            ReferenceInput -> referenceInputsTxBodyL .~ carrierIn
    Set.size carrierIn `shouldBe` 1
    _ <-
        accepted devnet user signers requested $
            Partial
                { spendable = UTxO wallet
                , named = UTxO carrier
                , redeemed = scriptRedeemers
                , body =
                    payTo requested
                        & bodyTxL . mintTxBodyL .~ mintOf script 1
                        & bodyTxL %~ naming
                }
    pure ()

--------------------------------------------------------------------------------
-- Keys and outputs
--------------------------------------------------------------------------------

-- | A signing key, made for this run.
newtype Key = Key (SignKeyDSIGN DSIGN)

-- | A new key from the system's source of randomness.
newKey :: IO Key
newKey =
    Key . genKeyDSIGN
        <$> readSeedFromSystemEntropy (seedSizeDSIGN (Proxy @DSIGN))

verificationKey :: Key -> VKey Witness
verificationKey (Key k) = VKey (deriveVerKeyDSIGN k)

-- | The address which the key alone can spend from.
keyAddress :: Key -> Addr
keyAddress key =
    Addr
        Testnet
        (KeyHashObj (coerceKeyRole (hashKey (verificationKey key))))
        StakeRefNull

ada :: Key -> Integer -> TxOut Conway
ada owner n =
    mkBasicTxOut
        (keyAddress owner)
        (MaryValue (Coin (n * 1_000_000)) mempty)

-- | A native script which needs every one of these keys.
allOf :: [Key] -> Script Conway
allOf keys =
    fromNativeScript
        $ RequireAllOf
        $ StrictSeq.fromList
            [ RequireSignature (asWitness (hashKey (verificationKey k)))
            | k <- keys
            ]

assetName :: AssetName
assetName = AssetName "T"

mintOf :: Script Conway -> Integer -> MultiAsset
mintOf script n =
    MultiAsset $
        Map.singleton
            (PolicyID (hashScript script))
            (Map.singleton assetName n)

assets :: Script Conway -> Integer -> MaryValue
assets script n = MaryValue (Coin 0) (mintOf script n)

tokensOf :: Script Conway -> MaryValue -> Integer
tokensOf script (MaryValue _ (MultiAsset m)) =
    Map.findWithDefault 0 assetName $
        Map.findWithDefault mempty (PolicyID (hashScript script)) m

spend :: Script Conway -> Redeemer
spend script =
    RedeemerMinting
        -- The CBOR encoding of the integer 0.
        (BS.singleton 0)
        (PolicyId (hashScript script))

--------------------------------------------------------------------------------
-- Balancing and submitting
--------------------------------------------------------------------------------

-- | What 'balanceTx' is given.
data Partial = Partial
    { spendable :: UTxO Conway
    -- ^ outputs coin selection can pick from
    , named :: UTxO Conway
    -- ^ outputs the transaction already spends or refers to
    , redeemed :: [Redeemer]
    , body :: Tx Conway
    }

payTo :: [TxOut Conway] -> Tx Conway
payTo outputs =
    mkBasicTx $
        mkBasicTxBody & outputsTxBodyL .~ StrictSeq.fromList outputs

payment :: UTxO Conway -> [TxOut Conway] -> Partial
payment wallet requested =
    Partial
        { spendable = wallet
        , named = mempty
        , redeemed = []
        , body = payTo requested
        }

-- | Balance with the parameters of the node, giving change to the owner.
balance :: Devnet -> Key -> Partial -> IO (Tx Conway)
balance devnet owner partial = do
    let change = keyAddress owner
    result <-
        runExceptT
            $ balanceTx
                (devnetPParams devnet)
                (devnetTimeTranslation devnet)
                AllKeyPaymentCredentials
                (constructUTxOIndex (spendable partial))
                (ChangeAddressGen (\() -> (change, ())) change)
                ()
            $ PartialTx
                (body partial)
                (named partial)
                (redeemed partial)
                (StakeKeyDepositMap mempty)
                mempty
    either (fail . ("balanceTx failed: " <>) . show) (pure . fst) result

sign :: [Key] -> Tx Conway -> Tx Conway
sign keys tx =
    tx & witsTxL . addrTxWitsL .~ Set.fromList (map witness keys)
  where
    witness key@(Key k) =
        WitVKey
            (verificationKey key)
            (signedDSIGN k (extractHash (hashAnnotated (tx ^. bodyTxL))))

{- | Sign, submit, and read the outputs back from the ledger. The outputs
under the transaction's ID must be those of its body, and must begin with
the outputs asked for. Gives the change outputs.
-}
settle
    :: Devnet
    -> [Key]
    -> [TxOut Conway]
    -- ^ the outputs asked for
    -> Tx Conway
    -> IO [TxOut Conway]
settle devnet signers requested balanced = do
    let signed = sign signers balanced
        outputs = toList (signed ^. bodyTxL . outputsTxBodyL)
        txid = txIdTx signed
    submit devnet signed >>= \case
        Left e -> fail $ "the node rejected the transaction:\n" <> e
        Right () -> pure ()
    onChain <- awaitOutputs devnet txid
    onChain
        `shouldBe` Map.fromList
            [(TxIn txid (TxIx i), o) | (i, o) <- zip [0 ..] outputs]
    take (length requested) outputs `shouldBe` requested
    pure $ drop (length requested) outputs

-- | Balance a transaction of the user and settle it, with change.
accepted
    :: Devnet
    -> Key
    -- ^ the user, who owns the inputs and gets the change
    -> [Key]
    -- ^ who else signs
    -> [TxOut Conway]
    -- ^ the outputs asked for
    -> Partial
    -> IO [TxOut Conway]
accepted devnet user others requested partial = do
    balanced <- balance devnet user partial
    change <- settle devnet (user : others) requested balanced
    change `shouldSatisfy` (not . null)
    forM_ change $ \o ->
        o
            `shouldSatisfy` ((== mkBasicTxOut (keyAddress user) mempty) . strip)
    pure change
  where
    strip o = o & valueTxOutL .~ mempty

{- | Pay these outputs from the genesis funds, giving them as they are in
the ledger.
-}
fund :: Devnet -> Key -> [TxOut Conway] -> IO (UTxO Conway)
fund devnet funder outputs = do
    wallet <- ownedBy devnet funder
    pay devnet funder [] outputs $ payment wallet outputs

-- | Like 'fund', for one output, which also receives newly minted tokens.
mintTo
    :: Devnet
    -> Key
    -> Key
    -> Script Conway
    -> MaryValue
    -> TxOut Conway
    -> IO (UTxO Conway)
mintTo devnet funder policyKey policy (MaryValue _ minted) output = do
    wallet <- ownedBy devnet funder
    pay devnet funder [policyKey] [output] $
        (payment wallet [output])
            { body =
                payTo [output]
                    & bodyTxL . mintTxBodyL .~ minted
                    & witsTxL . scriptTxWitsL
                        .~ Map.singleton (hashScript policy) policy
            }

pay
    :: Devnet
    -> Key
    -> [Key]
    -> [TxOut Conway]
    -> Partial
    -> IO (UTxO Conway)
pay devnet funder others outputs partial = do
    balanced <- balance devnet funder partial
    _ <- settle devnet (funder : others) outputs balanced
    let txid = txIdTx balanced
    pure
        $ UTxO
        $ Map.fromList
            [(TxIn txid (TxIx i), o) | (i, o) <- zip [0 ..] outputs]

ownedBy :: Devnet -> Key -> IO (UTxO Conway)
ownedBy devnet owner = do
    UTxO utxo <- queryUTxO devnet
    pure
        $ UTxO
        $ Map.filter ((== keyAddress owner) . (^. addrTxOutL)) utxo
