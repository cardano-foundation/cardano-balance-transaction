{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Cardano.Balance.Tx.ContentsSpec
Description : What balancing keeps and pays for

Balancing adds inputs, change and a fee. Everything the caller put into
the transaction is still there afterwards, and what the transaction
deposits is paid by the added inputs.
-}
module Cardano.Balance.Tx.ContentsSpec
    ( spec
    ) where

import Cardano.Balance.Tx.Balance
    ( ErrBalanceTx (..)
    , PartialTx (..)
    , StakeKeyDepositLookup (..)
    )
import Cardano.Balance.Tx.Eras
    ( Conway
    , Dijkstra
    , IsRecentEra
    )
import Cardano.Balance.Tx.Tx
    ( Tx
    )
import Cardano.Crypto.DSIGN
    ( SignKeyDSIGN
    , deriveVerKeyDSIGN
    , genKeyDSIGN
    )
import Cardano.Crypto.Seed
    ( mkSeedFromBytes
    )
import Cardano.Ledger.Address
    ( AccountAddress (..)
    , AccountId (..)
    , DirectDeposits (..)
    )
import Cardano.Ledger.Alonzo.TxWits
    ( TxDats (..)
    )
import Cardano.Ledger.Api
    ( addrTxWitsL
    , auxDataHashTxBodyL
    , auxDataTxL
    , bodyTxL
    , bootAddrTxWitsL
    , coinTxOutL
    , datsTxWitsL
    , datumTxOutL
    , feeTxBodyL
    , hashScript
    , hashTxAuxData
    , inputsTxBodyL
    , metadataTxAuxDataL
    , mkBasicTx
    , mkBasicTxAuxData
    , mkBasicTxBody
    , outputsTxBodyL
    , referenceScriptTxOutL
    , scriptTxWitsL
    , witsTxL
    )
import Cardano.Ledger.Api.UTxO
    ( UTxO (..)
    )
import Cardano.Ledger.BaseTypes
    ( Inclusive (..)
    , Network (..)
    , StrictMaybe (..)
    )
import Cardano.Ledger.Coin
    ( Coin (..)
    )
import Cardano.Ledger.Core
    ( EraScript (..)
    )
import Cardano.Ledger.Credential
    ( Credential (..)
    )
import Cardano.Ledger.Dijkstra.Scripts
    ( AccountBalanceInterval (..)
    , AccountBalanceIntervals (..)
    )
import Cardano.Ledger.Dijkstra.TxBody
    ( DijkstraEraTxBody (..)
    )
import Cardano.Ledger.Hashes
    ( extractHash
    , hashAnnotated
    )
import Cardano.Ledger.Keys
    ( BootstrapWitness (..)
    , ChainCode (..)
    , DSIGN
    , HasKeyRole (..)
    , VKey (..)
    , WitVKey (..)
    , asWitness
    , hashKey
    , signedDSIGN
    )
import Cardano.Ledger.Metadata
    ( Metadatum (..)
    )
import Cardano.Ledger.Plutus.Data
    ( Data (..)
    , Datum (..)
    , dataToBinaryData
    , hashData
    )
import Cardano.Ledger.Shelley.Scripts
    ( ShelleyEraScript (..)
    )
import Control.Lens
    ( (&)
    , (.~)
    , (^.)
    )
import Control.Monad
    ( void
    )
import Data.Foldable
    ( toList
    )
import Data.Word
    ( Word8
    )
import GHC.IsList
    ( fromList
    )
import Prelude
import Test.Hspec
    ( Spec
    , describe
    , expectationFailure
    , it
    , shouldBe
    )
import Test.Utils.Balance
    ( adaOut
    , balance
    , txIn
    )

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Sequence.Strict as StrictSeq
import qualified Data.Set as Set
import qualified PlutusLedgerApi.V1 as PV1

spec :: Spec
spec = describe "balancing keeps what the caller supplied" $ do
    describe "Conway" $ do
        let supplied = common @Conway
        it "keeps witnesses, datums, auxiliary data and outputs"
            $ balanced supplied
            $ keepsCommon supplied
        it "adds nothing but inputs, change and a fee" $
            balanced supplied $ \result ->
                spent result `shouldBe` Coin 0
        refusesWitnessed supplied

    describe "Dijkstra" $ do
        let supplied = dijkstra (common @Dijkstra)
        it "keeps witnesses, datums, auxiliary data and outputs"
            $ balanced supplied
            $ keepsCommon supplied
        it "keeps guards and required top-level guards" $
            balanced supplied $ \result -> do
                result ^. bodyTxL . guardsTxBodyL
                    `shouldBe` (supplied ^. bodyTxL . guardsTxBodyL)
                result ^. bodyTxL . requiredTopLevelGuardsTxBodyL
                    `shouldBe` ( supplied
                                    ^. bodyTxL . requiredTopLevelGuardsTxBodyL
                               )
        it "keeps direct deposits and both kinds of balance interval" $
            balanced supplied $ \result -> do
                result ^. bodyTxL . directDepositsTxBodyL
                    `shouldBe` (supplied ^. bodyTxL . directDepositsTxBodyL)
                result ^. bodyTxL . accountBalanceIntervalsTxBodyL
                    `shouldBe` ( supplied
                                    ^. bodyTxL . accountBalanceIntervalsTxBodyL
                               )
                result ^. bodyTxL . startingAccountBalanceIntervalsTxBodyL
                    `shouldBe` ( supplied
                                    ^. bodyTxL
                                        . startingAccountBalanceIntervalsTxBodyL
                               )
        it "pays the direct deposit from the added inputs" $
            balanced supplied $ \result ->
                spent result `shouldBe` deposit
        refusesWitnessed supplied

-- | Balance the transaction and check the result.
balanced
    :: (IsRecentEra era)
    => Tx era
    -> (Tx era -> IO ())
    -> IO ()
balanced supplied check =
    case balance wallet (partial supplied) of
        Left e -> expectationFailure (show e)
        Right result -> check result

partial :: (IsRecentEra era) => Tx era -> PartialTx era
partial tx =
    PartialTx
        { tx
        , extraUTxO = mempty
        , redeemers = []
        , stakeKeyDeposits = StakeKeyDepositMap mempty
        , timelockKeyWitnessCounts = mempty
        }

wallet :: (IsRecentEra era) => UTxO era
wallet =
    UTxO $
        Map.singleton
            (txIn (BS.replicate 32 1) 0)
            (adaOut 10_000_000_000)

-- | What the inputs hold beyond the outputs and the fee.
spent :: forall era. (IsRecentEra era) => Tx era -> Coin
spent result =
    Coin $
        sum [value o | (i, o) <- Map.toList (unUTxO (wallet @era)), used i]
            - sum (map value (toList (body ^. outputsTxBodyL)))
            - unCoin (body ^. feeTxBodyL)
  where
    body = result ^. bodyTxL
    used i = Set.member i (body ^. inputsTxBodyL)
    value o = unCoin (o ^. coinTxOutL)

keepsCommon :: (IsRecentEra era) => Tx era -> Tx era -> IO ()
keepsCommon supplied result = do
    result ^. witsTxL . scriptTxWitsL
        `shouldBe` (supplied ^. witsTxL . scriptTxWitsL)
    result ^. witsTxL . datsTxWitsL
        `shouldBe` (supplied ^. witsTxL . datsTxWitsL)
    result ^. auxDataTxL `shouldBe` (supplied ^. auxDataTxL)
    result ^. bodyTxL . auxDataHashTxBodyL
        `shouldBe` (supplied ^. bodyTxL . auxDataHashTxBodyL)
    let outputs t = toList (t ^. bodyTxL . outputsTxBodyL)
    take (length (outputs supplied)) (outputs result)
        `shouldBe` outputs supplied

{- | A transaction with a script witness, a datum, auxiliary data and an
output with an inline datum and a reference script.
-}
common :: forall era. (IsRecentEra era) => Tx era
common =
    mkBasicTx body
        & auxDataTxL .~ SJust aux
        & witsTxL . scriptTxWitsL
            .~ Map.singleton (hashScript script) script
        & witsTxL . datsTxWitsL
            .~ TxDats (Map.singleton (hashData datum) datum)
  where
    body =
        mkBasicTxBody
            & outputsTxBodyL .~ StrictSeq.singleton output
            & auxDataHashTxBodyL .~ SJust (hashTxAuxData aux)
    output =
        adaOut 3_000_000
            & datumTxOutL .~ Datum (dataToBinaryData datum)
            & referenceScriptTxOutL .~ SJust script
    aux =
        mkBasicTxAuxData
            & metadataTxAuxDataL .~ Map.singleton 674 (S "kept")
    script :: Script era
    script = fromNativeScript (mkRequireAllOf StrictSeq.empty)
    datum :: Data era
    datum = integerDatum

integerDatum :: (IsRecentEra era) => Data era
integerDatum = Data (PV1.I 42)

-- | The fields only Dijkstra has.
dijkstra :: Tx Dijkstra -> Tx Dijkstra
dijkstra tx =
    tx
        & bodyTxL . guardsTxBodyL .~ fromList [guard]
        & bodyTxL . requiredTopLevelGuardsTxBodyL
            .~ Map.singleton guard SNothing
        & bodyTxL . directDepositsTxBodyL
            .~ DirectDeposits (Map.singleton (account 2) deposit)
        & bodyTxL . accountBalanceIntervalsTxBodyL
            .~ AccountBalanceIntervals
                (Map.singleton (account 3) (AccountBalanceExact (Coin 5)))
        & bodyTxL . startingAccountBalanceIntervalsTxBodyL
            .~ AccountBalanceIntervals
                ( Map.singleton
                    (account 4)
                    (AccountBalanceLowerBound (Inclusive (Coin 1)))
                )
  where
    guard = KeyHashObj (coerceKeyRole (keyHash 1))
    account n =
        AccountAddress
            Testnet
            (AccountId (KeyHashObj (coerceKeyRole (keyHash n))))
    keyHash = hashKey . verificationKey

deposit :: Coin
deposit = Coin 7_000_000

{- | Existing key and bootstrap witnesses are refused, each counted
once.
-}
refusesWitnessed :: (IsRecentEra era) => Tx era -> Spec
refusesWitnessed supplied = do
    it "refuses a key witness" $
        refusal (withKey supplied)
            `shouldBe` Left (ErrBalanceTxExistingKeyWitnesses 1)
    it "refuses a bootstrap witness" $
        refusal (withBootstrap supplied)
            `shouldBe` Left (ErrBalanceTxExistingKeyWitnesses 1)
    it "counts both kinds" $
        refusal (withBootstrap (withKey supplied))
            `shouldBe` Left (ErrBalanceTxExistingKeyWitnesses 2)
  where
    refusal t = void (balance wallet (partial t))
    bodyHash = extractHash (hashAnnotated (supplied ^. bodyTxL))
    withKey t =
        t
            & witsTxL . addrTxWitsL
                .~ Set.singleton
                    ( WitVKey
                        (asWitness (verificationKey 8))
                        (signedDSIGN (signingKey 8) bodyHash)
                    )
    withBootstrap t =
        t
            & witsTxL . bootAddrTxWitsL
                .~ Set.singleton
                    ( BootstrapWitness
                        (asWitness (verificationKey 9))
                        (signedDSIGN (signingKey 9) bodyHash)
                        (ChainCode (fromList (replicate 32 0)))
                        (fromList [0xa0])
                    )

signingKey :: Word8 -> SignKeyDSIGN DSIGN
signingKey n = genKeyDSIGN (mkSeedFromBytes (BS.replicate 32 n))

verificationKey :: Word8 -> VKey kr
verificationKey = VKey . deriveVerKeyDSIGN . signingKey
