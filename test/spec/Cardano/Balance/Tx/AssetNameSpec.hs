{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Cardano.Balance.Tx.AssetNameSpec
Description : Asset names between the wallet and the ledger

A name of 0 to 32 bytes has the same bytes on both sides. A longer name
is refused: it is never shortened, dropped or given to the ledger.
-}
module Cardano.Balance.Tx.AssetNameSpec
    ( spec
    ) where

import Cardano.Balance.Tx.Balance
    ( ErrUpdateTx (..)
    , TxUpdate (..)
    , noTxUpdate
    , updateTx
    )
import Cardano.Balance.Tx.Eras
    ( Conway
    , Dijkstra
    , IsRecentEra
    )
import Cardano.Balance.Tx.Primitive.Convert
    ( fromLedgerAssetName
    , fromLedgerTokenBundle
    , toLedgerAssetName
    , toLedgerTokenBundle
    )
import Cardano.Balance.Tx.Tx
    ( Tx
    )
import Cardano.Crypto.DSIGN
    ( deriveVerKeyDSIGN
    , genKeyDSIGN
    )
import Cardano.Crypto.Seed
    ( mkSeedFromBytes
    )
import Cardano.Ledger.Api
    ( TxOut
    , addrTxWitsL
    , bodyTxL
    , mkBasicTx
    , mkBasicTxBody
    , outputsTxBodyL
    , witsTxL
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
import Cardano.Ledger.Mary.Value
    ( MaryValue (..)
    , MultiAsset (..)
    , assetNameToByteString
    )
import Control.Exception
    ( evaluate
    )
import Control.Lens
    ( (&)
    , (.~)
    , (^.)
    )
import Data.ByteString
    ( ByteString
    )
import Data.List
    ( nub
    , sort
    )
import Prelude
import Test.Hspec
    ( Spec
    , anyErrorCall
    , describe
    , it
    , shouldBe
    , shouldThrow
    )
import Test.QuickCheck
    ( Gen
    , arbitrary
    , checkCoverage
    , choose
    , cover
    , elements
    , forAll
    , frequency
    , listOf
    , property
    , vectorOf
    , (.&&.)
    , (===)
    )
import Test.Utils.Balance
    ( keyAddress
    )

import qualified Cardano.Balance.Tx.Primitive as W
import qualified Cardano.Balance.Tx.Primitive.Convert as Convert
import qualified Data.ByteString as BS
import qualified Data.Foldable as F
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

spec :: Spec
spec = describe "asset name" $ do
    it "keeps the bytes of a name of 0 to 32 bytes both ways" $
        property $
            checkCoverage $
                forAll genNameBytes $ \bytes ->
                    let name = W.UnsafeAssetName bytes
                        ledgerName = toLedgerAssetName name
                    in  cover 5 (BS.null bytes) "empty"
                            $ cover 5 (BS.length bytes == 32) "32 bytes"
                            $ cover 5 (BS.elem 0 bytes) "has a NUL byte"
                            $ cover 5 (BS.any (> 127) bytes) "high bytes"
                            $ (assetNameToByteString <$> ledgerName)
                                === Just bytes
                                .&&. (fromLedgerAssetName <$> ledgerName)
                                    === Just name

    it "keeps every asset of one policy apart, whatever its name length" $
        property $
            forAll genNames $ \names ->
                let bundle =
                        W.TokenBundle (W.Coin 1) $
                            W.fromFlatList
                                [ (asset (W.UnsafeAssetName n), W.TokenQuantity q)
                                | (n, q) <- zip names [1 ..]
                                ]
                    ledger@(MaryValue _ (MultiAsset policies)) =
                        toLedgerTokenBundle bundle
                in  concatMap
                        (map assetNameToByteString . Map.keys)
                        (Map.elems policies)
                        === sort names
                        .&&. fromLedgerTokenBundle ledger === bundle

    describe "of 33 bytes or more" $ do
        it "has no ledger name" $
            map (toLedgerAssetName . named) [33, 64]
                `shouldBe` [Nothing, Nothing]

        it "stops a token bundle conversion instead of being changed" $ do
            let bundle =
                    W.TokenBundle (W.Coin 1) $
                        W.fromFlatList
                            [(asset (named 33), W.TokenQuantity 1)]
            evaluate (toLedgerTokenBundle bundle)
                `shouldThrow` anyErrorCall

    describe "through updateTx" $ do
        describe "Conway" $
            throughUpdateTx @Conway Convert.fromConwayTxOut
        describe "Dijkstra" $
            throughUpdateTx @Dijkstra Convert.fromDijkstraTxOut
  where
    named n = W.UnsafeAssetName (BS.replicate n 0x61)

asset :: W.AssetName -> W.AssetId
asset = W.AssetId (W.UnsafeTokenPolicyId (W.Hash (BS.replicate 28 0x01)))

throughUpdateTx
    :: forall era
     . (IsRecentEra era)
    => (TxOut era -> W.TxOut)
    -> Spec
throughUpdateTx fromLedgerTxOut = do
    it "keeps a name of 32 bytes exactly" $
        fmap (map (assets . fromLedgerTxOut) . outputs) (add [[full]])
            `shouldBe` Right [[full]]

    it "refuses a name of 33 bytes, naming it" $
        refusalOf (add [[long]]) `shouldBe` Left (tooLong long)

    it "refuses it beside a name of the same first 32 bytes" $
        refusalOf (add [[full, long]]) `shouldBe` Left (tooLong long)

    it "refuses it in the second output" $
        refusalOf (add [[full], [long]]) `shouldBe` Left (tooLong long)

    it "reports existing key witnesses first" $
        refusalOf (updateTx witnessed (update [[long]]))
            `shouldBe` Left (ErrUpdateTxExistingKeyWitnesses 1)
  where
    full = W.UnsafeAssetName (BS.replicate 32 0x61)
    long = W.UnsafeAssetName (BS.replicate 33 0x61)
    tooLong = ErrUpdateTxAssetNameTooLong

    empty = mkBasicTx mkBasicTxBody :: Tx era
    witnessed = empty & witsTxL . addrTxWitsL .~ Set.singleton witness
    witness =
        let key = genKeyDSIGN (mkSeedFromBytes (BS.replicate 32 1))
        in  WitVKey
                (asWitness (VKey (deriveVerKeyDSIGN key)))
                ( signedDSIGN
                    key
                    (extractHash (hashAnnotated (empty ^. bodyTxL)))
                )

    add = updateTx empty . update
    update names =
        noTxUpdate
            { extraOutputs =
                [ W.TxOut address
                    $ W.TokenBundle (W.Coin 2_000_000)
                    $ W.fromFlatList
                        [(asset n, W.TokenQuantity 1) | n <- ns]
                | ns <- names
                ]
            }
    address = Convert.fromLedgerAddress keyAddress

    outputs tx = F.toList (tx ^. bodyTxL . outputsTxBodyL)
    assets (W.TxOut _ (W.TokenBundle _ tokens)) =
        [n | (W.AssetId _ n, _) <- W.toFlatList tokens]
    -- Without the transaction, which says nothing about a refusal.
    refusalOf = either Left (const (Right ()))

-- | Names of 0 to 32 bytes, the two ends often.
genNameBytes :: Gen ByteString
genNameBytes = do
    len <-
        frequency
            [ (1, pure 0)
            , (1, pure 32)
            , (4, choose (1, 31))
            ]
    BS.pack
        <$> vectorOf len (frequency [(1, elements [0, 255]), (3, arbitrary)])

-- | Distinct names that include the empty one and a 32-byte one.
genNames :: Gen [ByteString]
genNames = do
    others <- listOf genNameBytes
    pure $ nub $ BS.empty : BS.replicate 32 0 : others
