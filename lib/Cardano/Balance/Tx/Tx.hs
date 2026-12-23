{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

{- |
Copyright: © 2022 IOHK
License: Apache-2.0

Module containing primitive types and functionality appropriate for
constructing transactions.

Indented as a replacement to 'cardano-api' closer
to the ledger types, and only caring about the two latest eras (Cf.
'RecentEra'). Intended to be used by things like balanceTx, constructTx and
wallet migration.
-}
module Cardano.Balance.Tx.Tx
    ( -- ** Key witness counts
      KeyWitnessCounts (..)

      -- ** Misc
    , StandardCrypto

      -- * PParams
    , PParams
    , PParamsInAnyRecentEra (..)
    , toRecentEraGADT
    , FeePerByte (..)
    , getFeePerByte
    , feeOfBytes
    , maxScriptExecutionCost
    , stakeKeyDeposit
    , ProtVer (..)
    , Version

      -- * Tx
    , Tx
    , TxBody
    , serializeTx
    , deserializeTx
    , countedScripts
    , subTransactionIds

      -- * TxId
    , Ledger.TxId

      -- * TxOut
    , TxOut
    , BabbageTxOut (..)
    , TxOutInBabbage
    , TxOutInRecentEra (..)
    , ErrInvalidTxOutInEra (..)
    , unwrapTxOutInRecentEra
    , wrapTxOutInRecentEra
    , computeMinimumCoinForTxOut
    , isBelowMinimumCoinForTxOut

      -- ** Address
    , Address
    , unsafeAddressFromBytes

      -- ** Value
    , Value
    , modifyCoin
    , coin
    , Coin (..)

      -- ** Datum
    , Datum (..)

      -- *** Binary Data
    , BinaryData

      -- *** Datum Hash
    , DatumHash
    , datumHashFromBytes
    , datumHashToBytes

      -- ** Rewards
    , RewardAccount
    , pattern RewardAccount
    , StakeCredential

      -- ** Script
    , Script
    , Alonzo.isPlutusScript
    , ScriptHash

      -- * TxIn
    , TxIn
    , unsafeMkTxIn

      -- * UTxO
    , Shelley.UTxO (..)
    , utxoFromTxOutsInRecentEra
    , unsafeUtxoFromTxOutsInRecentEra
    , forceUTxOToEra

      -- * Policy and asset identifiers
    , type PolicyId
    , pattern PolicyId
    , AssetName

      -- * Balancing
    , evaluateTransactionBalance
    )
where

import Cardano.Balance.Tx.Eras
    ( Conway
    , Dijkstra
    , IsRecentEra (..)
    , LatestLedgerEra
    , MaybeInRecentEra (..)
    , RecentEra (..)
    )
import Cardano.Crypto.Hash
    ( Hash (UnsafeHash)
    )
import Cardano.Ledger.Allegra.Scripts
    ( Timelock
    )
import Cardano.Ledger.Alonzo.Scripts
    ( AlonzoScript (..)
    )
import Cardano.Ledger.Api
    ( TxOut
    , coinTxOutL
    , eraProtVerLow
    , upgradeTxOut
    )
import Cardano.Ledger.Api.UTxO
    ( UTxO (..)
    )
import Cardano.Ledger.Babbage.TxBody
    ( BabbageTxOut (..)
    )
import Cardano.Ledger.BaseTypes
    ( Network
    , ProtVer (..)
    , StrictMaybe (..)
    , Version
    , maybeToStrictMaybe
    , strictMaybeToMaybe
    )
import Cardano.Ledger.Coin
    ( Coin (..)
    , CoinPerByte (..)
    )
import Cardano.Ledger.Compactible
    ( fromCompact
    )
import Cardano.Ledger.Conway.Scripts
    ( PlutusScript (..)
    )
import Cardano.Ledger.Dijkstra.Scripts
    ( PlutusScript (..)
    )
import Cardano.Ledger.Hashes
    ( SafeHash
    , extractHash
    , unsafeMakeSafeHash
    )
import Cardano.Ledger.Mary
    ( MaryValue
    )
import Cardano.Ledger.Mary.Value
    ( AssetName
    )
import Cardano.Ledger.MemoBytes
    ( getMemoRawType
    )
import Cardano.Ledger.MempoolTx.Internal
    ( MempoolTx (UnsafeMkMempoolTx)
    , unwrapMempoolTx
    )
import Cardano.Ledger.Plutus.Data
    ( BinaryData
    , Datum (..)
    )
import Cardano.Ledger.State
    ( EraUTxO
        ( getScriptsHashesNeeded
        , getScriptsNeeded
        , getScriptsProvided
        )
    , ScriptsProvided (..)
    )
import Cardano.Ledger.Val
    ( coin
    , modifyCoin
    )
import Cardano.Protocol.Crypto
    ( StandardCrypto
    )
import Control.Arrow
    ( second
    , (>>>)
    )
import Data.ByteString
    ( ByteString
    )
import Data.ByteString.Short
    ( toShort
    )
import Data.Coerce
    ( coerce
    )
import Data.Generics.Internal.VL.Lens
    ( over
    , (^.)
    )
import Data.Generics.Labels
    (
    )
import Data.IntCast
    ( intCast
    , intCastMaybe
    )
import Data.Set
    ( Set
    )
import GHC.Stack
    ( HasCallStack
    )
import Numeric.Natural
    ( Natural
    )
import Prelude

import qualified Cardano.Balance.Tx.Primitive as W
import qualified Cardano.Balance.Tx.Primitive.Convert as Convert
import qualified Cardano.Crypto.Hash.Class as Crypto
import qualified Cardano.Ledger.Address as Ledger
import qualified Cardano.Ledger.Allegra.Scripts as Allegra
import qualified Cardano.Ledger.Alonzo.Core as Alonzo
import qualified Cardano.Ledger.Alonzo.Scripts as Alonzo
import qualified Cardano.Ledger.Api as Ledger
import qualified Cardano.Ledger.Babbage as Babbage
import qualified Cardano.Ledger.Babbage.TxBody as Babbage
import qualified Cardano.Ledger.Binary as Binary
import qualified Cardano.Ledger.Core as Core
import qualified Cardano.Ledger.Credential as Core
import qualified Cardano.Ledger.Dijkstra.Scripts as DijkstraScripts
import qualified Cardano.Ledger.Dijkstra.TxBody as Dijkstra
import qualified Cardano.Ledger.Keys as Keys
import qualified Cardano.Ledger.Mary.Value as Value
import qualified Cardano.Ledger.Plutus.Data as Alonzo
import qualified Cardano.Ledger.Shelley.UTxO as Shelley
import qualified Cardano.Ledger.TxIn as Ledger
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Foldable as F
import qualified Data.Map as Map
import qualified Data.Set as Set

--------------------------------------------------------------------------------
-- Key witness counts
--------------------------------------------------------------------------------

data KeyWitnessCounts = KeyWitnessCounts
    { nKeyWits :: !Word
    -- ^ "Normal" verification key witnesses introduced with the Shelley era.
    , nBootstrapWits :: !Word
    -- ^ Bootstrap key witnesses, a.k.a Byron witnesses.
    }
    deriving (Eq, Show)

instance Semigroup KeyWitnessCounts where
    KeyWitnessCounts s1 b1 <> KeyWitnessCounts s2 b2 =
        KeyWitnessCounts (s1 + s2) (b1 + b2)

instance Monoid KeyWitnessCounts where
    mempty = KeyWitnessCounts 0 0

--------------------------------------------------------------------------------
-- TxIn
--------------------------------------------------------------------------------

type Tx era = Core.Tx Core.TopTx era
type TxBody era = Core.TxBody Core.TopTx era

type TxIn = Ledger.TxIn

-- | Useful for testing
unsafeMkTxIn :: ByteString -> Word -> TxIn
unsafeMkTxIn hash ix =
    Ledger.mkTxInPartial
        (toTxId hash)
        (fromIntegral ix)
  where
    toTxId :: ByteString -> Ledger.TxId
    toTxId h =
        (Ledger.TxId (unsafeMakeSafeHash $ UnsafeHash $ toShort h))

--------------------------------------------------------------------------------
-- TxOut
--------------------------------------------------------------------------------

type TxOutInBabbage = Babbage.BabbageTxOut Conway

type Address = Ledger.Addr

type RewardAccount = Ledger.AccountAddress
type Script = AlonzoScript
type ScriptHash = Core.ScriptHash
type Value = MaryValue

pattern RewardAccount
    :: Network
    -> StakeCredential
    -> RewardAccount
pattern RewardAccount network credential =
    Ledger.AccountAddress network (Ledger.AccountId credential)

unsafeAddressFromBytes :: ByteString -> Address
unsafeAddressFromBytes bytes = case Ledger.decodeAddr bytes of
    Just addr -> addr
    Nothing -> error "unsafeAddressFromBytes: failed to deserialise"

type DatumHash = Alonzo.DataHash

datumHashFromBytes :: ByteString -> Maybe DatumHash
datumHashFromBytes = fmap unsafeMakeSafeHash <$> Crypto.hashFromBytes

datumHashToBytes :: SafeHash a -> ByteString
datumHashToBytes = Crypto.hashToBytes . extractHash

{- | Type representing a TxOut in the latest or previous era.

The underlying representation is isomorphic to 'TxOut LatestLedgerEra'.

Can be unwrapped using 'unwrapTxOutInRecentEra' or
'utxoFromTxOutsInRecentEra'.

Implementation assumes @TxOut latestEra ⊇ TxOut prevEra@ in the sense that
the latest era has not removed information from the @TxOut@. This allows
e.g. @ToJSON@ / @FromJSON@ instances to be written for two eras using only
one implementation.
-}
data TxOutInRecentEra
    = TxOutInRecentEra
        Address
        Value
        (Datum LatestLedgerEra)
        (Maybe (AlonzoScript LatestLedgerEra))

-- Same contents as 'TxOut LatestLedgerEra'.

wrapTxOutInRecentEra
    :: forall era
     . (IsRecentEra era)
    => TxOut era
    -> TxOutInRecentEra
wrapTxOutInRecentEra out = case recentEra @era of
    RecentEraDijkstra ->
        let
            BabbageTxOut addr v d s = out
        in
            TxOutInRecentEra addr v d (strictMaybeToMaybe s)
    RecentEraConway -> wrapTxOutInRecentEra @Dijkstra $ upgradeTxOut out

data ErrInvalidTxOutInEra
    = InlinePlutusV4ScriptNotSupportedInConway
    | GuardNativeScriptNotSupportedInConway
    deriving (Show, Eq)

unwrapTxOutInRecentEra
    :: forall era
     . (IsRecentEra era)
    => TxOutInRecentEra
    -> Either ErrInvalidTxOutInEra (TxOut era)
unwrapTxOutInRecentEra recentEraTxOut = case recentEra @era of
    RecentEraDijkstra -> pure $ recentEraToDijkstraTxOut recentEraTxOut
    RecentEraConway -> recentEraToConwayTxOut recentEraTxOut

recentEraToDijkstraTxOut
    :: TxOutInRecentEra
    -> Babbage.BabbageTxOut LatestLedgerEra
recentEraToDijkstraTxOut (TxOutInRecentEra addr val datum mscript) =
    Babbage.BabbageTxOut addr val datum (maybeToStrictMaybe mscript)

recentEraToConwayTxOut
    :: TxOutInRecentEra
    -> Either ErrInvalidTxOutInEra (BabbageTxOut Conway)
recentEraToConwayTxOut (TxOutInRecentEra addr val datum mscript) =
    Babbage.BabbageTxOut
        addr
        val
        (downgradeDatum datum)
        <$> (maybe (Right SNothing) (fmap SJust . downgradeScript) mscript)
  where
    downgradeDatum = \case
        Alonzo.NoDatum ->
            Alonzo.NoDatum
        Alonzo.DatumHash h ->
            Alonzo.DatumHash h
        Alonzo.Datum binaryData ->
            Alonzo.Datum (coerce binaryData)

    downgradeScript
        :: AlonzoScript Dijkstra
        -> Either ErrInvalidTxOutInEra (AlonzoScript Conway)
    downgradeScript = \case
        Alonzo.NativeScript timelockEra ->
            Alonzo.NativeScript <$> downgradeNativeScript timelockEra
        PlutusScript s ->
            PlutusScript <$> downgradePlutusScript s

    downgradeNativeScript
        :: DijkstraScripts.DijkstraNativeScript Dijkstra
        -> Either ErrInvalidTxOutInEra (Timelock Conway)
    downgradeNativeScript =
        \case
            script -> case getMemoRawType script of
                DijkstraScripts.DijkstraRequireSignature keyHash ->
                    Right $ Allegra.mkRequireSignatureTimelock keyHash
                DijkstraScripts.DijkstraRequireAllOf scripts ->
                    Allegra.mkRequireAllOfTimelock
                        <$> traverse downgradeNativeScript scripts
                DijkstraScripts.DijkstraRequireAnyOf scripts ->
                    Allegra.mkRequireAnyOfTimelock
                        <$> traverse downgradeNativeScript scripts
                DijkstraScripts.DijkstraRequireMOf required scripts ->
                    Allegra.mkRequireMOfTimelock required
                        <$> traverse downgradeNativeScript scripts
                DijkstraScripts.DijkstraTimeStart slotNo ->
                    Right $ Allegra.RequireTimeStart slotNo
                DijkstraScripts.DijkstraTimeExpire slotNo ->
                    Right $ Allegra.RequireTimeExpire slotNo
                DijkstraScripts.DijkstraRequireGuard _guard ->
                    Left GuardNativeScriptNotSupportedInConway

    downgradePlutusScript
        :: PlutusScript Dijkstra
        -> Either ErrInvalidTxOutInEra (PlutusScript Conway)
    downgradePlutusScript = \case
        DijkstraPlutusV1 s -> pure $ ConwayPlutusV1 s
        DijkstraPlutusV2 s -> pure $ ConwayPlutusV2 s
        DijkstraPlutusV3 s -> pure $ ConwayPlutusV3 s
        DijkstraPlutusV4 _s -> Left InlinePlutusV4ScriptNotSupportedInConway

--
-- MinimumUTxO
--

{- | Compute the minimum ada quantity required for a given 'TxOut'.

Unlike @Ledger.evaluateMinLovelaceOutput@, this function may return an
overestimation for the sake of satisfying the property:

@
    forall out.
    let
        c = computeMinimumCoinForUTxO out
    in
        forall c' >= c.
        not $ isBelowMinimumCoinForTxOut modifyTxOutCoin (const c') out
@

This makes it easy for callers to create outputs with near-minimum ada
quantities regardless of the fact that modifying the ada 'Coin' value may
itself change the size and min-ada requirement.
-}
computeMinimumCoinForTxOut
    :: forall era
     . (IsRecentEra era)
    => PParams era
    -> TxOut era
    -> Coin
computeMinimumCoinForTxOut pp out =
    Core.getMinCoinTxOut pp (withMaxLengthSerializedCoin out)
  where
    withMaxLengthSerializedCoin
        :: TxOut era
        -> TxOut era
    withMaxLengthSerializedCoin =
        over coinTxOutL (const $ Convert.toLedgerCoin W.txOutMaxCoin)

isBelowMinimumCoinForTxOut
    :: forall era
     . (IsRecentEra era)
    => PParams era
    -> TxOut era
    -> Bool
isBelowMinimumCoinForTxOut pp out =
    actualCoin < requiredMin
  where
    -- IMPORTANT to use the exact minimum from the ledger function, and not our
    -- overestimating 'computeMinimumCoinForTxOut'.
    requiredMin = Core.getMinCoinTxOut pp out
    actualCoin = out ^. coinTxOutL

--------------------------------------------------------------------------------
-- UTxO
--------------------------------------------------------------------------------

{- | Construct a 'UTxO era' using 'TxOutInRecentEra'.

Used to have a possibility for failure when we supported Alonzo and Babbage,
and could possibly become failable again with future eras.
-}
utxoFromTxOutsInRecentEra
    :: (IsRecentEra era)
    => [(TxIn, TxOutInRecentEra)]
    -> Either ErrInvalidTxOutInEra (Shelley.UTxO era)
utxoFromTxOutsInRecentEra =
    fmap (Shelley.UTxO . Map.fromList)
        . mapM (secondM unwrapTxOutInRecentEra)
  where
    secondM :: (Monad m) => (o -> m o') -> (i, o) -> m (i, o')
    secondM f (i, o) = f o >>= \o' -> return (i, o')

unsafeUtxoFromTxOutsInRecentEra
    :: (IsRecentEra era)
    => [(TxIn, TxOutInRecentEra)]
    -> Shelley.UTxO era
unsafeUtxoFromTxOutsInRecentEra =
    either (error . show) id . utxoFromTxOutsInRecentEra

forceUTxOToEra
    :: forall era1 era2
     . (IsRecentEra era1, IsRecentEra era2)
    => UTxO era1
    -> Either ErrInvalidTxOutInEra (UTxO era2)
forceUTxOToEra (UTxO utxo) =
    utxoFromTxOutsInRecentEra
        $ map (second wrapTxOutInRecentEra)
        $ Map.toList utxo

--------------------------------------------------------------------------------
-- Tx
--------------------------------------------------------------------------------

serializeTx
    :: forall era
     . (IsRecentEra era)
    => Tx era
    -> ByteString
serializeTx tx = case recentEra @era of
    RecentEraConway -> serialize (UnsafeMkMempoolTx tx)
    RecentEraDijkstra -> serialize (UnsafeMkMempoolTx tx)
  where
    serialize :: (Binary.EncCBOR a) => a -> ByteString
    serialize = Binary.serialize' (eraProtVerLow @era)

{- | Read a transaction in the form 'serializeTx' writes. The ledger's
decoder also accepts some older forms. Calls 'error' on bytes it
refuses.
-}
deserializeTx
    :: forall era
     . (IsRecentEra era)
    => ByteString
    -> Tx era
deserializeTx bs = case recentEra @era of
    RecentEraConway -> unwrapMempoolTx (decode bs)
    RecentEraDijkstra -> unwrapMempoolTx (decode bs)
  where
    decode :: (Binary.DecCBOR (Binary.Annotator a)) => ByteString -> a
    decode =
        either (error . show) id
            . Binary.decodeFullAnnotator
                (eraProtVerLow @era)
                "Tx"
                Binary.decCBOR
            . BSL.fromStrict

{- | The IDs of the sub-transactions a transaction carries. Conway
transactions carry none.
-}
subTransactionIds
    :: forall era
     . (IsRecentEra era)
    => Tx era
    -> Set Ledger.TxId
subTransactionIds tx = case recentEra @era of
    RecentEraConway -> Set.empty
    RecentEraDijkstra ->
        Set.fromList
            . map Core.txIdTx
            . F.toList
            $ tx ^. (Core.bodyTxL . Dijkstra.subTransactionsTxBodyL)

{- | The scripts counted in a transaction's script integrity hash and in
its key witness estimate. Those of the witness set always count. Every
other script the transaction needs counts too, when the ledger finds it
in the reference script of a spent or reference input of the given UTxO
or, in Dijkstra since CIP-172, of one of its own new outputs. A script
found twice counts once.
-}
countedScripts
    :: forall era
     . (IsRecentEra era)
    => Shelley.UTxO era
    -> Tx era
    -> Map.Map ScriptHash (Script era)
countedScripts utxo tx =
    witnesses
        <> Map.restrictKeys
            (unScriptsProvided (getScriptsProvided utxo tx))
            ( getScriptsHashesNeeded
                (getScriptsNeeded utxo (tx ^. Core.bodyTxL))
            )
  where
    witnesses = tx ^. (Core.witsTxL . Alonzo.scriptTxWitsL)

--------------------------------------------------------------------------------
-- PParams
--------------------------------------------------------------------------------

type PParams = Core.PParams

data PParamsInAnyRecentEra where
    PParamsInAnyRecentEra
        :: (IsRecentEra era)
        => RecentEra era
        -> PParams era
        -> PParamsInAnyRecentEra

toRecentEraGADT
    :: MaybeInRecentEra PParams
    -> Either String PParamsInAnyRecentEra
toRecentEraGADT = \case
    InNonRecentEraByron -> Left "Byron"
    InNonRecentEraShelley -> Left "Shelley"
    InNonRecentEraAllegra -> Left "Allegra"
    InNonRecentEraMary -> Left "Mary"
    InNonRecentEraAlonzo -> Left "Alonzo"
    InNonRecentEraBabbage -> Left "Babbage"
    InRecentEraConway a ->
        Right $ PParamsInAnyRecentEra recentEra a
    InRecentEraDijkstra a ->
        Right $ PParamsInAnyRecentEra recentEra a

-- | The 'minfeeA' protocol parameter in unit @lovelace/byte@.
newtype FeePerByte = FeePerByte Natural
    deriving (Show, Eq)

getFeePerByte
    :: forall era
     . (HasCallStack, IsRecentEra era)
    => PParams era
    -> FeePerByte
getFeePerByte pp =
    unsafeCoinToFee $
        fromCompact $
            unCoinPerByte $
                case recentEra @era of
                    RecentEraConway -> pp ^. Core.ppTxFeePerByteL
                    RecentEraDijkstra -> pp ^. Core.ppTxFeePerByteL
  where
    unsafeCoinToFee :: Coin -> FeePerByte
    unsafeCoinToFee =
        unCoin >>> intCastMaybe >>> \case
            Just fee -> FeePerByte fee
            Nothing -> error "Impossible: min fee protocol parameter is negative"

feeOfBytes :: FeePerByte -> Natural -> Coin
feeOfBytes (FeePerByte perByte) bytes = Coin $ intCast $ perByte * bytes

type ExUnitPrices = Alonzo.Prices

type ExUnits = Alonzo.ExUnits

txscriptfee :: ExUnitPrices -> ExUnits -> Coin
txscriptfee = Alonzo.txscriptfee

maxScriptExecutionCost :: (IsRecentEra era) => PParams era -> Coin
maxScriptExecutionCost pp =
    txscriptfee (pp ^. Alonzo.ppPricesL) (pp ^. Alonzo.ppMaxTxExUnitsL)

stakeKeyDeposit :: (IsRecentEra era) => PParams era -> Coin
stakeKeyDeposit pp = pp ^. Core.ppKeyDepositL

--------------------------------------------------------------------------------
-- Balancing
--------------------------------------------------------------------------------

{- | Evaluate the /balance/ of a transaction using the ledger.

The balance is defined as:
@
(value consumed by transaction) - (value produced by transaction)
@

For a transaction to be valid, it must have a balance of __zero__.

Note that the fee field of the transaction affects the balance, and
is not automatically the minimum fee.
-}
evaluateTransactionBalance
    :: forall era
     . (IsRecentEra era)
    => PParams era
    -> (StakeCredential -> Maybe Coin)
    -> Shelley.UTxO era
    -> TxBody era
    -> Core.Value era
evaluateTransactionBalance pp depositLookup =
    Ledger.evalBalanceTxBody
        pp
        depositLookup
        assumePoolIsReg
  where
    -- Checks whether a pool with a supplied 'PoolStakeId' is already
    -- registered.
    --
    -- There is no requirement to answer this question for all stake pool
    -- credentials, just those that have their registration certificates
    -- included in the supplied 'TxBody'.
    -- TODO [ADP-3274] Query actual registration status
    --
    -- https://cardanofoundation.atlassian.net/browse/ADP-3274
    assumePoolIsReg _keyHash = True

--------------------------------------------------------------------------------
-- Policy and asset identifiers
--------------------------------------------------------------------------------

type PolicyId = Value.PolicyID

{-# COMPLETE PolicyId #-}
pattern PolicyId
    :: Core.ScriptHash
    -> Value.PolicyID
pattern PolicyId h = Value.PolicyID h

--------------------------------------------------------------------------------
-- Stake Credential
--------------------------------------------------------------------------------

type StakeCredential = Core.Credential Keys.Staking
