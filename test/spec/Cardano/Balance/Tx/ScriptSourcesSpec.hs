{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Cardano.Balance.Tx.ScriptSourcesSpec
Description : Scripts counted wherever the transaction takes them from

A transaction can take a script from its witness set, from the reference
script of an input it spends or refers to and, since Dijkstra, from one
of its own new outputs. In both recent eras a needed script counts in the script integrity hash, whichever of these
carries it. It counts in the key witness estimate when it is known
before coin selection. Expected hashes and minimum fees are computed by
the ledger's own functions.
-}
module Cardano.Balance.Tx.ScriptSourcesSpec
    ( spec
    ) where

import Cardano.Balance.Tx.Balance
    ( ChangeAddressGen (..)
    , ErrBalanceTx (..)
    , ErrBalanceTxInternalError (..)
    , PartialTx (..)
    , Redeemer (..)
    , StakeKeyDepositLookup (..)
    , UTxOAssumptions (..)
    , balanceTx
    , constructUTxOIndex
    )
import Cardano.Balance.Tx.Eras
    ( Conway
    , Dijkstra
    , IsRecentEra
    )
import Cardano.Balance.Tx.Gen
    ( mockPParams
    )
import Cardano.Balance.Tx.Redeemers
    ( ErrAssignRedeemers (..)
    )
import Cardano.Balance.Tx.Sign
    ( TimelockKeyWitnessCounts (..)
    )
import Cardano.Balance.Tx.TimeTranslation
    ( TimeTranslation
    , timeTranslationFromEpochInfo
    )
import Cardano.Balance.Tx.Tx
    ( PParams
    , Tx
    , serializeTx
    , pattern PolicyId
    , pattern RewardAccount
    )
import Cardano.Crypto.DSIGN
    ( SignKeyDSIGN
    , deriveVerKeyDSIGN
    , genKeyDSIGN
    )
import Cardano.Crypto.Hash.Class
    ( hashToBytes
    )
import Cardano.Crypto.Seed
    ( mkSeedFromBytes
    )
import Cardano.Ledger.Address
    ( Addr (..)
    )
import Cardano.Ledger.Alonzo.Plutus.Context
    ( EraPlutusTxInfo
    )
import Cardano.Ledger.Alonzo.Tx
    ( ScriptIntegrityHash
    , hashScriptIntegrity
    , mkScriptIntegrity
    )
import Cardano.Ledger.Alonzo.UTxO
    ( AlonzoEraUTxO (..)
    )
import Cardano.Ledger.Api
    ( TransactionScriptFailure (..)
    , Withdrawals (..)
    , addrTxWitsL
    , bodyTxL
    , coinTxOutL
    , feeTxBodyL
    , hashScript
    , inputsTxBodyL
    , isNativeScript
    , mintTxBodyL
    , mkBasicTx
    , mkBasicTxBody
    , mkBasicTxOut
    , outputsTxBodyL
    , ppMaxTxExUnitsL
    , ppProtocolVersionL
    , referenceInputsTxBodyL
    , referenceScriptTxOutL
    , scriptIntegrityHashTxBodyL
    , scriptTxWitsL
    , withdrawalsTxBodyL
    , witsTxL
    )
import Cardano.Ledger.Api.UTxO
    ( UTxO (..)
    )
import Cardano.Ledger.BaseTypes
    ( Network (..)
    , ProtVer (..)
    , StrictMaybe (..)
    )
import Cardano.Ledger.Coin
    ( Coin (..)
    )
import Cardano.Ledger.Core
    ( EraScript (..)
    , eraProtVerLow
    )
import Cardano.Ledger.Credential
    ( Credential (..)
    , StakeReference (..)
    )
import Cardano.Ledger.Hashes
    ( KeyHash (..)
    , ScriptHash
    , extractHash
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
    ( MultiAsset (..)
    , PolicyID (..)
    , mkAssetName
    )
import Cardano.Ledger.Plutus.ExUnits
    ( ExUnits (..)
    )
import Cardano.Ledger.Plutus.Language
    ( Language (..)
    )
import Cardano.Ledger.Shelley.API.Mempool
    ( ApplyTx (..)
    )
import Cardano.Ledger.Shelley.Scripts
    ( ShelleyEraScript (..)
    )
import Cardano.Ledger.State
    ( EraUTxO (..)
    )
import Cardano.Ledger.TxIn
    ( TxIn
    )
import Cardano.Ledger.Val
    ( inject
    )
import Control.Lens
    ( (&)
    , (.~)
    , (^.)
    )
import Control.Monad
    ( forM_
    )
import Control.Monad.Random
    ( evalRand
    , getRandom
    , mkStdGen
    )
import Control.Monad.Trans.Except
    ( runExceptT
    )
import Data.ByteArray.Encoding
    ( Base (..)
    , convertToBase
    )
import Data.Time.Clock.POSIX
    ( posixSecondsToUTCTime
    )
import Data.Word
    ( Word8
    )
import GHC.IsList
    ( fromList
    )
import Prelude
import Test.Cardano.Ledger.Alonzo.Arbitrary
    ( alwaysSucceeds
    )
import Test.Hspec
    ( Spec
    , describe
    , expectationFailure
    , it
    , shouldBe
    , shouldSatisfy
    )

import qualified Cardano.Address.KeyHash as CA
import qualified Cardano.Address.Script as CA
import qualified Cardano.Balance.Tx.Primitive as W
import qualified Cardano.Balance.Tx.Primitive.Convert as Convert
import qualified Cardano.Slotting.EpochInfo as Slotting
import qualified Cardano.Slotting.Slot as Slotting
import qualified Cardano.Slotting.Time as Slotting
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.Foldable as F
import qualified Data.Map.Strict as Map
import qualified Data.Sequence.Strict as StrictSeq
import qualified Data.Set as Set

spec :: Spec
spec = describe "script taken from any source" $ do
    describe "Conway" $ do
        sourcesSpec @Conway
        conwayOutputSpec
        unchangedSpec @Conway beforeConway tightBeforeConway
    describe "Dijkstra" $ do
        sourcesSpec @Dijkstra
        newOutputSpec
        unchangedSpec @Dijkstra beforeDijkstra tightBeforeDijkstra

{- | The ledger classes needed to build the transactions and to ask the
ledger which Plutus languages they use.
-}
type LedgerEra era =
    ( IsRecentEra era
    , ApplyTx era
    , AlonzoEraUTxO era
    , EraPlutusTxInfo 'PlutusV1 era
    , EraPlutusTxInfo 'PlutusV2 era
    )

-- | Where the transaction takes a script from.
data Source
    = Witness
    | SpentInput
    | ReferenceInput
    | NewOutput
    deriving (Eq, Show)

-- | A script and every place the transaction carries it in.
data Carried era = Carried (Script era) [Source]

-- | A wallet output: its number, lovelace, and reference script, if any.
data WalletOutput era
    = WalletOutput Word8 Integer (Maybe (Script era))

-- | A transaction to balance.
data Request era = Request
    { requestPParams :: PParams era
    , randomSeed :: Int
    , callerCounts :: TimelockKeyWitnessCounts
    , minted :: [Carried era]
    -- ^ policies the transaction mints under
    , withdrawn :: [Carried era]
    -- ^ reward accounts the transaction withdraws from
    , unused :: [Carried era]
    -- ^ scripts the transaction carries and does not need
    , payments :: [Integer]
    -- ^ lovelace of each output the transaction pays
    , wallet :: [WalletOutput era]
    , walletLock :: Maybe [Word8]
    {- ^ the wallet outputs are locked by a script which needs all these
    keys, or by the payment key
    -}
    }

request :: PParams era -> Request era
request pparams =
    Request
        { requestPParams = pparams
        , randomSeed = 0
        , callerCounts = mempty
        , minted = []
        , withdrawn = []
        , unused = []
        , payments = []
        , wallet = [WalletOutput 1 100_000_000 Nothing]
        , walletLock = Nothing
        }

-- | The sources a script can be in without being part of the witnesses.
inputSources :: [Source]
inputSources = [SpentInput, ReferenceInput]

sourcesSpec :: forall era. (LedgerEra era) => Spec
sourcesSpec = do
    plutusSpec @era
    nativeSpec @era
    precisionSpec @era
    lateSpec @era
    knownSpec @era

plutusSpec :: forall era. (LedgerEra era) => Spec
plutusSpec = describe "Plutus, adds to the integrity hash" $ do
    forM_ inputSources $ \source -> do
        it ("the language of a script from " <> show source) $
            checkIntegrityHash @era
                [PlutusV2]
                (request plutusPParams){minted = [Carried v2 [source]]}

        it ("both languages, for a witness and " <> show source) $
            checkIntegrityHash @era
                [PlutusV1, PlutusV2]
                (request plutusPParams)
                    { minted =
                        [Carried v2 [Witness], Carried v1 [source]]
                    }

        it ("the language of a withdrawal script from " <> show source) $
            checkIntegrityHash @era
                [PlutusV2]
                (request plutusPParams)
                    { withdrawn = [Carried v2 [source]]
                    }

    it "a language once, for two scripts from inputs" $
        checkIntegrityHash @era
            [PlutusV2]
            (request plutusPParams)
                { minted =
                    [ Carried v2 [ReferenceInput]
                    , Carried otherV2 [SpentInput]
                    ]
                }

    it "a language once, for a witness and a script from an input" $
        checkIntegrityHash @era
            [PlutusV2]
            (request plutusPParams)
                { minted =
                    [ Carried v2 [Witness]
                    , Carried otherV2 [ReferenceInput]
                    ]
                }
  where
    v1 = alwaysSucceeds @'PlutusV1 @era 2
    v2 = alwaysSucceeds @'PlutusV2 @era 2
    otherV2 = alwaysSucceeds @'PlutusV2 @era 3

nativeSpec :: forall era. (LedgerEra era) => Spec
nativeSpec = describe "native, pays for the signatures" $ do
    forM_ inputSources $ \source -> do
        it ("of a script from " <> show source) $
            paysAtLeast @era
                [1, 2, 3, paymentKey]
                (request mockPParams)
                    { minted = [Carried allOfThree [source]]
                    }

        it ("of both scripts, for a witness and " <> show source) $
            paysAtLeast @era
                [1, 2, 3, 5, 6, paymentKey]
                (request mockPParams)
                    { minted =
                        [ Carried allOfTwo [Witness]
                        , Carried allOfThree [source]
                        ]
                    }

        it ("of a withdrawal script from " <> show source) $
            paysAtLeast @era
                [1, 2, 3, paymentKey]
                (request mockPParams)
                    { withdrawn = [Carried allOfThree [source]]
                    }

    it "of a script from a reference input beside a Plutus one" $ do
        (tx, utxo) <-
            balanced @era
                (request plutusPParams)
                    { minted =
                        [ Carried (alwaysSucceeds @'PlutusV2 2) [Witness]
                        , Carried allOfThree [ReferenceInput]
                        ]
                    }
        feeOf tx
            `shouldSatisfy` ( >=
                                minimumFee
                                    plutusPParams
                                    utxo
                                    [1, 2, 3, paymentKey]
                                    tx
                            )
        matchesLedgerHash [PlutusV2] tx utxo

precisionSpec :: forall era. (LedgerEra era) => Spec
precisionSpec = describe "counts exactly what is needed" $ do
    forM_ inputSources $ \source -> do
        it ("no language of an unneeded script from " <> show source) $
            checkIntegrityHash @era
                [PlutusV2]
                (request plutusPParams)
                    { minted = [Carried v2 [Witness]]
                    , unused = [Carried v1 [source]]
                    }

        it ("no signature of an unneeded script from " <> show source) $ do
            (tx, utxo) <-
                balanced @era
                    (request mockPParams)
                        { unused = [Carried allOfThree [source]]
                        }
            integrityHashOf tx `shouldBe` SNothing
            feeOf tx
                `shouldBe` minimumFee mockPParams utxo [paymentKey] tx

        it ("as many signatures as the caller says, from " <> show source) $
            paysExactly @era
                [1, paymentKey]
                (request mockPParams)
                    { callerCounts = countFor @era anyOfThree 1
                    , minted = [Carried anyOfThree [source]]
                    }

        it ("no signature if the caller says zero, from " <> show source) $
            paysExactly @era
                [paymentKey]
                (request mockPParams)
                    { callerCounts = countFor @era anyOfThree 0
                    , minted = [Carried anyOfThree [source]]
                    }

        it ("nothing for a caller entry of another script, " <> show source) $
            paysExactly @era
                [1, 2, 3, paymentKey]
                (request mockPParams)
                    { callerCounts = countFor @era allOfTwo 7
                    , minted = [Carried allOfThree [source]]
                    }

    forM_
        [ [Witness, SpentInput]
        , [Witness, ReferenceInput]
        , inputSources
        ]
        $ \sources ->
            it ("once, a script from " <> show sources) $
                paysExactly @era
                    [1, 2, 3, paymentKey]
                    (request mockPParams)
                        { minted = [Carried allOfThree sources]
                        }

    it "the language of an unneeded witness script" $ do
        (tx, _) <-
            balanced @era
                (request plutusPParams)
                    { minted = [Carried v2 [Witness]]
                    , unused = [Carried v1 [Witness]]
                    }
        integrityHashOf tx
            `shouldBe` expectedHash
                plutusPParams
                (Set.fromList [PlutusV1, PlutusV2])
                tx

    it "the signatures of an unneeded witness script" $
        paysExactly @era
            [1, 2, 3, paymentKey]
            (request mockPParams)
                { unused = [Carried allOfThree [Witness]]
                }
  where
    v1 = alwaysSucceeds @'PlutusV1 @era 2
    v2 = alwaysSucceeds @'PlutusV2 @era 2

{- | What balancing chose, and where it left the random numbers. When the
fee fell short, the rest is what had been chosen by then.
-}
data Chosen = Chosen
    { shortBy :: Maybe Integer
    , chosenWallet :: [Word8]
    , chosenOutputs :: [Integer]
    , chosenFee :: Integer
    , drawnNext :: Int
    }
    deriving (Eq, Show)

chosen
    :: forall era. (LedgerEra era) => Request era -> Either String Chosen
chosen r = case balancing outcome of
    Right tx -> Right $ describeChoice Nothing tx
    Left
        ( ErrBalanceTxInternalError
                (ErrUnderestimatedFee (Coin missing) tx _)
            ) -> Right $ describeChoice (Just missing) tx
    Left e -> Left $ show e
  where
    outcome = attempt r
    describeChoice missing tx =
        Chosen
            { shortBy = missing
            , chosenWallet =
                [ i
                | WalletOutput i _ _ <- wallet r
                , input i `Set.member` (tx ^. bodyTxL . inputsTxBodyL)
                ]
            , chosenOutputs =
                [ lovelace
                | o <- F.toList (tx ^. bodyTxL . outputsTxBodyL)
                , let Coin lovelace = o ^. coinTxOutL
                ]
            , chosenFee = unCoin (feeOf tx)
            , drawnNext = nextDraw outcome
            }

{- | A script which only a wallet output carries is in the transaction if
coin selection happens to pick that output. Its signatures are not paid
for: the choices are those of the previous revision, errors included.
-}
lateSpec :: forall era. (LedgerEra era) => Spec
lateSpec = describe "script that arrives only with a selected input" $ do
    forM_ (shapes @era) $ \(label, script, before) ->
        it ("is chosen for as before, " <> label) $
            chosen
                (request mockPParams)
                    { minted = [Carried script []]
                    , wallet =
                        [WalletOutput 1 100_000_000 (Just script)]
                    }
                `shouldBe` Right before

    forM_ (zip [0 ..] twoOutputs) $ \(seed, before) ->
        it ("is chosen for as before, from two outputs, seed " <> show seed) $
            chosen
                (request (mockPParams @era))
                    { randomSeed = seed
                    , minted = [Carried (signedBy paymentKey) []]
                    , wallet =
                        [ WalletOutput
                            1
                            100_000_000
                            (Just (signedBy paymentKey))
                        , WalletOutput 9 100_000_000 Nothing
                        ]
                    }
                `shouldBe` Right before

    it "adds the language of a Plutus script, and changes nothing else" $ do
        let script = alwaysSucceeds @'PlutusV2 @era 2
            r =
                (request plutusPParams)
                    { minted = [Carried script []]
                    , wallet = [WalletOutput 1 100_000_000 (Just script)]
                    }
        chosen r `shouldBe` Right plutusBefore
        (tx, utxo) <- balanced r
        matchesLedgerHash [PlutusV2] tx utxo

    it "changes nothing when coin selection leaves the output" $ do
        (tx, utxo) <-
            balanced @era
                (request mockPParams)
                    { minted = [Carried allOfThree []]
                    , wallet =
                        [ WalletOutput 1 100_000_000 Nothing
                        , WalletOutput 9 100_000_000 (Just allOfThree)
                        ]
                    }
        tx ^. bodyTxL . inputsTxBodyL `shouldBe` Set.singleton (input 1)
        feeOf tx
            `shouldBe` minimumFee mockPParams utxo [paymentKey] tx

{- | A script known before coin selection is paid for in full, also when
selection adds inputs, and when a selected output carries the same script.

The added output's script bytes are not estimated, so they must fit in
what selection leaves for the fee. With a larger script balancing ends in
'ErrUnderestimatedFee', as on the previous revision.
-}
knownSpec :: forall era. (LedgerEra era) => Spec
knownSpec = describe "script known before selection, adding inputs" $ do
    forM_ [Witness, SpentInput, ReferenceInput] $ \source ->
        forM_
            [ ("", Nothing)
            , (", carried by the added input too", Just allOfTwo)
            ]
            $ \(label, carried) ->
                it ("is paid for, from " <> show source <> label) $ do
                    (tx, utxo) <-
                        balanced @era
                            (request mockPParams)
                                { minted =
                                    [Carried allOfTwo [source]]
                                , payments = [20_000_000]
                                , wallet =
                                    [WalletOutput 1 100_000_000 carried]
                                }
                    tx
                        ^. bodyTxL
                            . inputsTxBodyL
                        `shouldSatisfy` Set.member (input 1)
                    feeOf tx
                        `shouldSatisfy` ( >=
                                            minimumFee
                                                mockPParams
                                                utxo
                                                [5, 6, paymentKey]
                                                tx
                                        )

    it "is paid for, when balancing adds it for a selected input" $ do
        (tx, utxo) <-
            balanced @era
                (request mockPParams)
                    { walletLock = Just [5, 6]
                    , payments = [7_000_000]
                    }
        Map.keys (tx ^. witsTxL . scriptTxWitsL)
            `shouldBe` [hashScript (allOfTwo @era)]
        feeOf tx
            `shouldSatisfy` (>= minimumFee mockPParams utxo [5, 6] tx)

-- | The address of an output which needs all these keys to be spent.
lockedBy :: forall era. (IsRecentEra era) => [Word8] -> Addr
lockedBy keys =
    Addr
        Testnet
        ( ScriptHashObj
            $ hashScript
            $ fromNativeScript @era
            $ mkRequireAllOf
            $ signatures keys
        )
        StakeRefNull

-- | The shape coin selection assumes for the scripts locking the wallet.
lockTemplate :: CA.ScriptTemplate
lockTemplate =
    CA.ScriptTemplate mempty $
        CA.RequireAllOf
            [CA.RequireSignatureOf (CA.Cosigner i) | i <- [0, 1]]

keySignature :: Word8 -> CA.Script CA.KeyHash
keySignature i =
    case hashKey (verificationKey i) of
        KeyHash h ->
            CA.RequireSignatureOf (CA.KeyHash CA.Payment (hashToBytes h))

-- | Dijkstra also finds a script in one of the transaction's new outputs.
newOutputSpec :: Spec
newOutputSpec = describe "script of a new output" $ do
    describe "Plutus, adds to the integrity hash" $ do
        forM_ [Witness, NewOutput] $ \source ->
            it ("the language of a script from " <> show source) $
                checkIntegrityHash @Dijkstra
                    [PlutusV2]
                    (request plutusPParams){minted = [Carried v2 [source]]}

        forM_ [Witness, SpentInput, ReferenceInput] $ \source ->
            it ("both languages, for a new output and " <> show source) $
                checkIntegrityHash @Dijkstra
                    [PlutusV1, PlutusV2]
                    (request plutusPParams)
                        { minted =
                            [ Carried v2 [NewOutput]
                            , Carried v1 [source]
                            ]
                        }

        it "a language once, for a script found twice" $
            checkIntegrityHash @Dijkstra
                [PlutusV2]
                (request plutusPParams)
                    { minted =
                        [Carried v2 [NewOutput, ReferenceInput]]
                    }

        it "nothing for a script not needed, from NewOutput" $
            checkIntegrityHash @Dijkstra
                [PlutusV2]
                (request plutusPParams)
                    { minted = [Carried v2 [Witness]]
                    , unused = [Carried v1 [NewOutput]]
                    }

    describe "native, pays for the signatures" $ do
        forM_ [Witness, NewOutput] $ \source ->
            it ("of a script from " <> show source) $
                paysAtLeast @Dijkstra
                    [1, 2, 3, paymentKey]
                    (request mockPParams)
                        { minted = [Carried allOfThree [source]]
                        }

        forM_ [Witness, SpentInput, ReferenceInput] $ \source ->
            it ("of both scripts, for a new output and " <> show source) $
                paysAtLeast @Dijkstra
                    [1, 2, 3, 5, 6, paymentKey]
                    (request mockPParams)
                        { minted =
                            [ Carried allOfThree [NewOutput]
                            , Carried allOfTwo [source]
                            ]
                        }

        it "of a script from a reference input beside a new output's" $ do
            (tx, utxo) <-
                balanced @Dijkstra
                    (request plutusPParams)
                        { minted =
                            [ Carried v2 [NewOutput]
                            , Carried allOfThree [ReferenceInput]
                            ]
                        }
            feeOf tx
                `shouldSatisfy` ( >=
                                    minimumFee
                                        plutusPParams
                                        utxo
                                        [1, 2, 3, paymentKey]
                                        tx
                                )
            matchesLedgerHash [PlutusV2] tx utxo

        forM_ [[Witness, NewOutput], [SpentInput, NewOutput]] $ \sources ->
            it ("once, a script from " <> show sources) $
                paysExactly @Dijkstra
                    [1, 2, 3, paymentKey]
                    (request mockPParams)
                        { minted = [Carried allOfThree sources]
                        }

        it "no signature of an unneeded script from NewOutput" $
            paysExactly @Dijkstra
                [paymentKey]
                (request mockPParams)
                    { unused = [Carried allOfThree [NewOutput]]
                    }

        it "as many signatures as the caller says, from NewOutput" $
            paysExactly @Dijkstra
                [1, paymentKey]
                (request mockPParams)
                    { callerCounts = countFor @Dijkstra anyOfThree 1
                    , minted = [Carried anyOfThree [NewOutput]]
                    }
  where
    v1 = alwaysSucceeds @'PlutusV1 @Dijkstra 2
    v2 = alwaysSucceeds @'PlutusV2 @Dijkstra 2

-- | Conway does not look for a script in a new output.
conwayOutputSpec :: Spec
conwayOutputSpec = describe "script of a new output, not found" $ do
    it "does not find a Plutus script there" $
        case balancing $
            attempt @Conway
                (request plutusPParams)
                    { minted =
                        [ Carried
                            (alwaysSucceeds @'PlutusV2 2)
                            [NewOutput]
                        ]
                    } of
            Left
                ( ErrBalanceTxAssignRedeemers
                        ( ErrAssignRedeemersScriptFailure
                                _
                                MissingScript{}
                            )
                    ) -> pure ()
            other -> expectationFailure $ take 200 $ show other

    it "does not count the signers of a script there" $ do
        (tx, _) <-
            balanced @Conway
                (request mockPParams)
                    { minted = [Carried allOfThree [NewOutput]]
                    }
        -- The figure of the release before the fix of issue 54.
        feeOf tx `shouldBe` Coin 173_553

-- | Native scripts, and what the previous revision chose with each.
shapes
    :: forall era. (IsRecentEra era) => [(String, Script era, Chosen)]
shapes =
    [
        ( "one signature, the payment key"
        , signedBy paymentKey
        , fitting 99_831_419 168_581
        )
    , ("one signature, another key", signedBy 1, fitting 99_831_419 168_581)
    , ("all of two", allOfTwo, fitting 99_829_879 170_121)
    , ("all of three", allOfThree, short 352)
    , ("any of three", anyOfThree, short 352)
    ,
        ( "two of three"
        , fromNativeScript
            $ mkRequireMOf 2
            $ signatures [1, 2, paymentKey]
        , short 396
        )
    ]

{- | What the previous revision chose from two outputs, one of them
carrying the policy, with the random seeds 0, 1 and 2.
-}
twoOutputs :: [Chosen]
twoOutputs =
    [ Chosen Nothing [1] [99_831_419] 168_581 (-3_689_361_183_592_386_664)
    , Chosen Nothing [9] [99_832_827] 167_173 8_873_074_891_056_462_818
    , Chosen Nothing [1] [99_831_419] 168_581 560_996_353_185_190_935
    ]

-- | What the previous revision chose with a Plutus script.
plutusBefore :: Chosen
plutusBefore = fitting 99_828_369 171_631

{- | The next random number after one selection from the single output
with seed 0.
-}
afterOneSelection :: Int
afterOneSelection = -7_749_304_166_575_005_736

-- | The single output was spent, with this change and fee.
fitting :: Integer -> Integer -> Chosen
fitting change fee =
    Chosen Nothing [1] [change] fee afterOneSelection

{- | The single output was spent, and the fee then fell short by this
much.
-}
short :: Integer -> Chosen
short by =
    Chosen (Just by) [1] [99_828_823] 157_537 afterOneSelection

signedBy :: (IsRecentEra era) => Word8 -> Script era
signedBy i =
    fromNativeScript
        $ mkRequireSignature
        $ asWitness
        $ hashKey
        $ verificationKey i

-- | The bytes Conway gave on the revision before this behaviour.
beforeConway :: BS.ByteString
beforeConway =
    "84a300d901028582582031313131313131313131313131313131313131313131"
        <> "3131313131313131313100825820323232323232323232323232323232323232"
        <> "3232323232323232323232323232008258203333333333333333333333333333"
        <> "3333333333333333333333333333333333330082582036363636363636363636"
        <> "3636363636363636363636363636363636363636363600825820373737373737"
        <> "373737373737373737373737373737373737373737373737373700018282581d"
        <> "60b89520cd956f7b0adbba16df0d26bd015a427955e3bf8faae069118d1a006a"
        <> "cfc082581d60b89520cd956f7b0adbba16df0d26bd015a427955e3bf8faae069"
        <> "118d1a00772ccf021a0002e531a0f5f6"

-- | The bytes Dijkstra gave on the revision before this behaviour.
beforeDijkstra :: BS.ByteString
beforeDijkstra =
    "83a300d901028582582031313131313131313131313131313131313131313131"
        <> "3131313131313131313100825820323232323232323232323232323232323232"
        <> "3232323232323232323232323232008258203333333333333333333333333333"
        <> "3333333333333333333333333333333333330082582036363636363636363636"
        <> "3636363636363636363636363636363636363636363600825820373737373737"
        <> "373737373737373737373737373737373737373737373737373700018282581d"
        <> "60b89520cd956f7b0adbba16df0d26bd015a427955e3bf8faae069118d1a006a"
        <> "cfc082581d60b89520cd956f7b0adbba16df0d26bd015a427955e3bf8faae069"
        <> "118d1a00772ccf021a0002e531a0f6"

-- | The same for the wallet with no lovelace to spare, in Conway.
tightBeforeConway :: BS.ByteString
tightBeforeConway =
    "84a300d901028182582031313131313131313131313131313131313131313131"
        <> "3131313131313131313100018182581d60b89520cd956f7b0adbba16df0d26bd"
        <> "015a427955e3bf8faae069118d1a001e8480021a00029411a0f5f6"

-- | The same for the wallet with no lovelace to spare, in Dijkstra.
tightBeforeDijkstra :: BS.ByteString
tightBeforeDijkstra =
    "83a300d901028182582031313131313131313131313131313131313131313131"
        <> "3131313131313131313100018182581d60b89520cd956f7b0adbba16df0d26bd"
        <> "015a427955e3bf8faae069118d1a001e8480021a00029411a0f6"

{- | A transaction without scripts has the bytes the previous revision
gave it, and balancing it draws the same random numbers.
-}
unchangedSpec
    :: forall era
     . (LedgerEra era)
    => BS.ByteString
    -> BS.ByteString
    -> Spec
unchangedSpec before tightBefore =
    describe "a transaction without scripts" $ do
        it "is the same as before, byte for byte, and as random"
            $ sameAsBefore before (-671_361_615_797_363_841)
            $ (request @era mockPParams)
                { payments = [7_000_000]
                , wallet =
                    [ WalletOutput i 3_000_000 Nothing
                    | i <- [1 .. 8]
                    ]
                }

        -- 2_168_977 is the smallest single output the previous revision
        -- could make this payment from.
        it "is the same as before with no lovelace to spare"
            $ sameAsBefore tightBefore afterOneSelection
            $ (request @era mockPParams)
                { payments = [2_000_000]
                , wallet = [WalletOutput 1 2_168_977 Nothing]
                }

sameAsBefore
    :: (LedgerEra era) => BS.ByteString -> Int -> Request era -> IO ()
sameAsBefore bytes draw r =
    case balancing outcome of
        Left e -> expectationFailure $ show e
        Right tx ->
            (convertToBase Base16 (serializeTx tx), nextDraw outcome)
                `shouldBe` (bytes, draw)
  where
    outcome = attempt r

-- | The fee covers at least the transaction signed with these keys.
paysAtLeast
    :: forall era. (LedgerEra era) => [Word8] -> Request era -> IO ()
paysAtLeast keys r = do
    (tx, utxo) <- balanced r
    feeOf tx
        `shouldSatisfy` (>= minimumFee (requestPParams r) utxo keys tx)

-- | The fee is the minimum for the transaction signed with these keys.
paysExactly
    :: forall era. (LedgerEra era) => [Word8] -> Request era -> IO ()
paysExactly keys r = do
    (tx, utxo) <- balanced r
    feeOf tx `shouldBe` minimumFee (requestPParams r) utxo keys tx

-- | What one call of 'balanceTx' gave.
data Outcome era = Outcome
    { balancing :: Either (ErrBalanceTx era) (Tx era)
    , resolved :: UTxO era
    -- ^ Every output the transaction can resolve.
    , nextDraw :: Int
    -- ^ The next random number after balancing.
    }

{- | Balance a transaction that mints one asset under each minted script and
withdraws from the reward account of each withdrawn one, carrying those
and the unused scripts in their places.
-}
attempt
    :: forall era
     . (LedgerEra era)
    => Request era
    -> Outcome era
attempt r =
    Outcome
        { balancing = result
        , resolved = UTxO (Map.union inputs walletMap)
        , nextDraw = draw
        }
  where
    mint =
        MultiAsset $
            Map.fromList
                [ (PolicyID (hashScript s), Map.singleton name 1)
                | Carried s _ <- minted r
                , Just name <- [mkAssetName (fromList [0x54])]
                ]
    accounts =
        [ (RewardAccount Testnet (ScriptHashObj (hashScript s)), s)
        | Carried s _ <- withdrawn r
        ]
    body =
        mkBasicTxBody
            & inputsTxBodyL
                .~ idsFrom SpentInput
            & referenceInputsTxBodyL
                .~ idsFrom ReferenceInput
            & outputsTxBodyL
                .~ StrictSeq.fromList
                    ( [output address l Nothing | l <- payments r]
                        <> [ output address 3_000_000 (Just s)
                           | (s, NewOutput) <- places
                           ]
                    )
            & mintTxBodyL
                .~ mint
            & withdrawalsTxBodyL
                .~ Withdrawals
                    (Map.fromList [(a, Coin 1_000_000) | (a, _) <- accounts])
    redeemers =
        [ RedeemerMinting plutusData (PolicyId (hashScript s))
        | Carried s _ <- minted r
        , not (isNativeScript s)
        ]
            <> [ RedeemerRewarding plutusData a
               | (a, s) <- accounts
               , not (isNativeScript s)
               ]
    -- The CBOR encoding of the integer 0.
    plutusData = BS.singleton 0
    partial =
        PartialTx
            (mkBasicTx body & witsTxL . scriptTxWitsL .~ witnesses)
            (UTxO inputs)
            redeemers
            (StakeKeyDepositMap mempty)
            (callerCounts r)
    (result, draw) =
        flip evalRand (mkStdGen (randomSeed r)) $ do
            balanced' <-
                runExceptT $
                    balanceTx
                        (requestPParams r)
                        timeTranslation
                        assumptions
                        (constructUTxOIndex (UTxO walletMap))
                        (ChangeAddressGen (\() -> (address, ())) address)
                        ()
                        partial
            (fst <$> balanced',) <$> getRandom
    assumptions = case walletLock r of
        Nothing -> AllKeyPaymentCredentials
        Just keys ->
            AllScriptPaymentCredentialsFrom
                lockTemplate
                (const (CA.RequireAllOf (map keySignature keys)))
    walletAddress = maybe address (lockedBy @era) (walletLock r)
    places =
        [ (s, p)
        | Carried s ps <- minted r <> withdrawn r <> unused r
        , p <- ps
        ]
    witnesses =
        Map.fromList [(hashScript s, s) | (s, Witness) <- places]
    -- One input of the wallet's user for each script an input carries,
    -- numbered apart from the wallet outputs.
    referenced =
        zip
            [20 ..]
            [(s, p) | (s, p) <- places, p `elem` inputSources]
    inputs =
        Map.fromList
            [ (input i, output address 10_000_000 (Just s))
            | (i, (s, _)) <- referenced
            ]
    idsFrom source =
        Set.fromList [input i | (i, (_, p)) <- referenced, p == source]
    walletMap =
        Map.fromList
            [ (input i, output walletAddress lovelace s)
            | WalletOutput i lovelace s <- wallet r
            ]
    output owner lovelace carriedScript =
        let plain = mkBasicTxOut owner (inject (Coin lovelace))
        in  maybe
                plain
                (\s -> plain & referenceScriptTxOutL .~ SJust s)
                carriedScript

-- | A balanced transaction, and what it can resolve.
balanced
    :: forall era
     . (LedgerEra era)
    => Request era
    -> IO (Tx era, UTxO era)
balanced r =
    case balancing outcome of
        Left e -> fail $ show e
        Right tx -> pure (tx, resolved outcome)
  where
    outcome = attempt r

{- | Balance a Plutus transaction, and compare the integrity hash in the
body with the one the ledger computes over the languages it says are used.
-}
checkIntegrityHash
    :: forall era
     . (LedgerEra era)
    => [Language]
    -> Request era
    -> IO ()
checkIntegrityHash languages r = do
    (tx, utxo) <- balanced r
    matchesLedgerHash languages tx utxo

matchesLedgerHash
    :: forall era
     . (LedgerEra era)
    => [Language]
    -> Tx era
    -> UTxO era
    -> IO ()
matchesLedgerHash languages tx utxo = do
    let used =
            plutusLanguagesUsedStAnnTx $
                mkStAnnTx
                    epochInfo
                    systemStart
                    plutusPParams
                    utxo
                    mempty
                    tx
    used `shouldBe` Set.fromList languages
    integrityHashOf tx `shouldBe` expectedHash plutusPParams used tx

integrityHashOf
    :: (IsRecentEra era) => Tx era -> StrictMaybe ScriptIntegrityHash
integrityHashOf tx = tx ^. bodyTxL . scriptIntegrityHashTxBodyL

expectedHash
    :: (IsRecentEra era)
    => PParams era
    -> Set.Set Language
    -> Tx era
    -> StrictMaybe ScriptIntegrityHash
expectedHash pparams languages tx =
    hashScriptIntegrity <$> mkScriptIntegrity pparams tx languages

plutusPParams :: forall era. (IsRecentEra era) => PParams era
plutusPParams =
    mockPParams
        & ppProtocolVersionL
            .~ ProtVer (eraProtVerLow @era) 0
        & ppMaxTxExUnitsL
            .~ ExUnits 100_000_000 100_000_000_000

allOfThree :: forall era. (IsRecentEra era) => Script era
allOfThree = fromNativeScript (mkRequireAllOf (signatures [1, 2, 3]))

allOfTwo :: forall era. (IsRecentEra era) => Script era
allOfTwo = fromNativeScript (mkRequireAllOf (signatures [5, 6]))

-- | Any one of three keys, the payment key among them.
anyOfThree :: forall era. (IsRecentEra era) => Script era
anyOfThree =
    fromNativeScript (mkRequireAnyOf (signatures [1, 2, paymentKey]))

signatures
    :: (IsRecentEra era)
    => [Word8]
    -> StrictSeq.StrictSeq (NativeScript era)
signatures keys =
    StrictSeq.fromList
        [ mkRequireSignature (asWitness (hashKey (verificationKey i)))
        | i <- keys
        ]

countFor
    :: (IsRecentEra era)
    => Script era
    -> Word
    -> TimelockKeyWitnessCounts
countFor s n =
    TimelockKeyWitnessCounts
        (Map.singleton (hashScript s :: ScriptHash) (fromIntegral n))

feeOf :: (IsRecentEra era) => Tx era -> Coin
feeOf tx = tx ^. bodyTxL . feeTxBodyL

-- | The ledger's minimum fee for the transaction signed with these keys.
minimumFee
    :: (IsRecentEra era)
    => PParams era
    -> UTxO era
    -> [Word8]
    -> Tx era
    -> Coin
minimumFee pparams utxo keys tx = getMinFeeTxUtxo pparams signed utxo
  where
    signed =
        tx & witsTxL . addrTxWitsL .~ Set.fromList (map sign keys)
    sign i =
        WitVKey
            (asWitness (verificationKey i))
            ( signedDSIGN
                (signingKey i)
                (extractHash (hashAnnotated (tx ^. bodyTxL)))
            )

signingKey :: Word8 -> SignKeyDSIGN DSIGN
signingKey i = genKeyDSIGN (mkSeedFromBytes (BS.replicate 32 i))

verificationKey :: Word8 -> VKey Witness
verificationKey i = VKey (deriveVerKeyDSIGN (signingKey i))

paymentKey :: Word8
paymentKey = 4

address :: Addr
address =
    Addr
        Testnet
        (KeyHashObj (coerceKeyRole (hashKey (verificationKey paymentKey))))
        StakeRefNull

input :: Word8 -> TxIn
input i =
    Convert.toLedgerTxIn $ W.TxIn (B8.replicate 32 (toEnum (48 + n))) 0
  where
    n = fromIntegral i

epochInfo :: (Monad m) => Slotting.EpochInfo m
epochInfo =
    Slotting.fixedEpochInfo
        (Slotting.EpochSize 21_600)
        (Slotting.slotLengthFromSec 1)

systemStart :: Slotting.SystemStart
systemStart = Slotting.SystemStart (posixSecondsToUTCTime 0)

timeTranslation :: TimeTranslation
timeTranslation = timeTranslationFromEpochInfo systemStart epochInfo
