{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Cardano.Balance.Tx.SizeEstimateSpec
Description : The signed size estimate against the signed transaction

With the exact number of key witnesses, the estimate is the size of the
submitted transaction in Dijkstra, and one byte below it in Conway,
where the ledger measures a transaction without its validity flag.
-}
module Cardano.Balance.Tx.SizeEstimateSpec
    ( spec
    ) where

import Cardano.Balance.Tx.Eras
    ( Conway
    , Dijkstra
    , IsRecentEra
    )
import Cardano.Balance.Tx.Gen
    ( mockPParams
    )
import Cardano.Balance.Tx.Primitive
    ( TxSize (..)
    )
import Cardano.Balance.Tx.Sign
    ( KeyWitnessCounts (..)
    , estimateSignedTxSize
    )
import Cardano.Balance.Tx.Tx
    ( Tx
    , serializeTx
    )
import Cardano.Crypto.DSIGN
    ( deriveVerKeyDSIGN
    , genKeyDSIGN
    )
import Cardano.Crypto.Seed
    ( mkSeedFromBytes
    )
import Cardano.Ledger.Api
    ( addrTxWitsL
    , auxDataHashTxBodyL
    , auxDataTxL
    , bodyTxL
    , hashTxAuxData
    , inputsTxBodyL
    , metadataTxAuxDataL
    , mkBasicTx
    , mkBasicTxAuxData
    , mkBasicTxBody
    , outputsTxBodyL
    , witsTxL
    )
import Cardano.Ledger.BaseTypes
    ( StrictMaybe (..)
    )
import Cardano.Ledger.Hashes
    ( extractHash
    , hashAnnotated
    )
import Cardano.Ledger.Keys
    ( VKey (..)
    , WitVKey (..)
    , asWitness
    , signedDSIGN
    )
import Cardano.Ledger.Metadata
    ( Metadatum (..)
    )
import Control.Lens
    ( (&)
    , (.~)
    , (^.)
    )
import Data.Word
    ( Word8
    )
import Prelude
import Test.Hspec
    ( Spec
    , describe
    , it
    , shouldBe
    )
import Test.Utils.Balance
    ( adaOut
    , txIn
    )

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Sequence.Strict as StrictSeq
import qualified Data.Set as Set

spec :: Spec
spec =
    describe "signed size estimate" $
        mapM_ witnesses [1, 2, 5]
  where
    witnesses n = describe (show n <> " key witnesses") $ do
        it "is the submitted size in Dijkstra" $
            bytesAbove @Dijkstra n `shouldBe` 0
        it "is one byte below the submitted size in Conway" $
            bytesAbove @Conway n `shouldBe` 1

-- | Submitted size of the signed transaction minus its estimate.
bytesAbove :: forall era. (IsRecentEra era) => Word8 -> Integer
bytesAbove n =
    toInteger (BS.length (serializeTx signed)) - toInteger estimate
  where
    TxSize estimate =
        estimateSignedTxSize
            mockPParams
            (KeyWitnessCounts (fromIntegral n) 0)
            unsigned

    signed :: Tx era
    signed =
        unsigned
            & witsTxL . addrTxWitsL
                .~ Set.fromList (map sign [1 .. n])

    unsigned :: Tx era
    unsigned = mkBasicTx body & auxDataTxL .~ SJust aux

    body =
        mkBasicTxBody
            & inputsTxBodyL
                .~ Set.fromList
                    [txIn (BS.replicate 32 i) 0 | i <- [1 .. n]]
            & outputsTxBodyL .~ StrictSeq.singleton (adaOut 2_000_000)
            & auxDataHashTxBodyL .~ SJust (hashTxAuxData aux)

    aux =
        mkBasicTxAuxData
            & metadataTxAuxDataL .~ Map.singleton 674 (S "size")

    sign i =
        let key = genKeyDSIGN (mkSeedFromBytes (BS.replicate 32 i))
        in  WitVKey
                (asWitness (VKey (deriveVerKeyDSIGN key)))
                ( signedDSIGN
                    key
                    (extractHash (hashAnnotated (unsigned ^. bodyTxL)))
                )
