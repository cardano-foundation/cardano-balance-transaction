{-# LANGUAGE NumericUnderscores #-}

-- | Balancing a transaction with a small fixed wallet.
module Test.Utils.Balance
    ( balance
    , balanceWithIndex
    , keyAddress
    , txIn
    , adaOut
    )
where

import Cardano.Balance.Tx.Balance
    ( ChangeAddressGen (..)
    , ErrBalanceTx
    , PartialTx
    , UTxOAssumptions (..)
    , UTxOIndex
    , balanceTx
    , constructUTxOIndex
    )
import Cardano.Balance.Tx.Eras
    ( IsRecentEra
    )
import Cardano.Balance.Tx.Gen
    ( mockPParams
    )
import Cardano.Balance.Tx.TimeTranslation
    ( TimeTranslation
    , timeTranslationFromEpochInfo
    )
import Cardano.Balance.Tx.Tx
    ( Address
    , Tx
    , TxIn
    )
import Cardano.Ledger.Api
    ( TxOut
    , mkBasicTxOut
    )
import Cardano.Ledger.Api.UTxO
    ( UTxO
    )
import Cardano.Ledger.Coin
    ( Coin (..)
    )
import Cardano.Ledger.Val
    ( inject
    )
import Control.Monad.Random
    ( evalRand
    , mkStdGen
    )
import Control.Monad.Trans.Except
    ( runExceptT
    )
import Data.ByteString
    ( ByteString
    )
import Data.Time.Clock.POSIX
    ( posixSecondsToUTCTime
    )
import Data.Word
    ( Word32
    )
import Prelude

import qualified Cardano.Balance.Tx.Primitive as W
import qualified Cardano.Balance.Tx.Primitive.Convert as Convert
import qualified Cardano.Slotting.EpochInfo as Slotting
import qualified Cardano.Slotting.Slot as Slotting
import qualified Cardano.Slotting.Time as Slotting
import qualified Data.ByteString as BS

-- | Balance with the given wallet UTxO and one change address.
balance
    :: (IsRecentEra era)
    => UTxO era
    -> PartialTx era
    -> Either (ErrBalanceTx era) (Tx era)
balance utxo = balanceWithIndex (constructUTxOIndex utxo)

-- | Balance with the given wallet index and one change address.
balanceWithIndex
    :: (IsRecentEra era)
    => UTxOIndex era
    -> PartialTx era
    -> Either (ErrBalanceTx era) (Tx era)
balanceWithIndex walletIndex partialTx =
    fmap fst
        $ flip evalRand (mkStdGen 0)
        $ runExceptT
        $ balanceTx
            mockPParams
            timeTranslation
            AllKeyPaymentCredentials
            walletIndex
            (ChangeAddressGen (\() -> (keyAddress, ())) keyAddress)
            ()
            partialTx

timeTranslation :: TimeTranslation
timeTranslation =
    timeTranslationFromEpochInfo
        (Slotting.SystemStart (posixSecondsToUTCTime 0))
        ( Slotting.fixedEpochInfo
            (Slotting.EpochSize 21_600)
            (Slotting.slotLengthFromSec 1)
        )

-- | A payment key address.
keyAddress :: Address
keyAddress =
    Convert.toLedgerAddress
        $ W.Address
        $ BS.pack
            [ 0x60
            , 0xb1
            , 0xe5
            , 0xe0
            , 0xfb
            , 0x74
            , 0xc8
            , 0x6c
            , 0x80
            , 0x1f
            , 0x64
            , 0x68
            , 0x41
            , 0xe0
            , 0x7c
            , 0xdb
            , 0x42
            , 0xdf
            , 0x8b
            , 0x82
            , 0xef
            , 0x3c
            , 0xe4
            , 0xe5
            , 0x7c
            , 0xb5
            , 0x41
            , 0x2e
            , 0x77
            ]

-- | The input with the given transaction id and index.
txIn :: ByteString -> Word32 -> TxIn
txIn tid ix = Convert.toLedgerTxIn (W.TxIn tid ix)

-- | An output of the given lovelace at 'keyAddress'.
adaOut :: (IsRecentEra era) => Integer -> TxOut era
adaOut = mkBasicTxOut keyAddress . inject . Coin
