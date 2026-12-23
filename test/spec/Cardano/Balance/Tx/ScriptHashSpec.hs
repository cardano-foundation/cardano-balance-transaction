{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Cardano.Balance.Tx.ScriptHashSpec
Description : Hashes of the scripts a wallet supplies

A script supplied through 'TxUpdate' is the same script in both eras, so
it has the same hash. The expected hashes are those @cardano-cli@
computes for the same scripts.
-}
module Cardano.Balance.Tx.ScriptHashSpec
    ( spec
    ) where

import Cardano.Balance.Tx.Balance
    ( TxUpdate (..)
    , noTxUpdate
    , updateTx
    )
import Cardano.Balance.Tx.Eras
    ( Conway
    , Dijkstra
    , IsRecentEra
    )
import Cardano.Ledger.Api
    ( mkBasicTx
    , mkBasicTxBody
    , scriptTxWitsL
    , witsTxL
    )
import Control.Lens
    ( (^.)
    )
import Prelude
import Test.Hspec
    ( Spec
    , describe
    , it
    , shouldBe
    )

import qualified Cardano.Address.KeyHash as CA
import qualified Cardano.Address.Script as CA
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map

spec :: Spec
spec = describe "script hash of scripts supplied to updateTx" $ do
    it "Conway" $ hashes @Conway `shouldBe` expected
    it "Dijkstra" $ hashes @Dijkstra `shouldBe` expected
  where
    -- Both scripts must be there: the second update keeps the first one.
    expected =
        [ "0fe108461eb55e73aff325d9f1da7c39a2be0772a1c36e2c49dc00fe"
        , "ef2c9d2dac7aa2d46c4fd57807a394dd7bf7f9dea8004f80d330d0a4"
        ]

-- | The script witness keys after supplying two scripts one after the other.
hashes :: forall era. (IsRecentEra era) => [String]
hashes =
    case updateTx (mkBasicTx @era mkBasicTxBody) (supply signature)
        >>= \tx -> updateTx tx (supply nested) of
        Left e -> [show e]
        Right tx ->
            map hex $ Map.keys $ tx ^. witsTxL . scriptTxWitsL
  where
    supply script = noTxUpdate{extraInputScripts = [script]}
    -- 'show' of a script hash, without the constructor around it.
    hex = takeWhile (/= '"') . drop 1 . dropWhile (/= '"') . show

-- | @test/data/dijkstra-nested/policy.script@
signature :: CA.Script CA.KeyHash
signature = CA.RequireSignatureOf keyHash

-- | @test/data/dijkstra-nested/multisig.script@
nested :: CA.Script CA.KeyHash
nested =
    CA.RequireAllOf
        [ signature
        , CA.RequireSomeOf
            1
            [CA.ActiveFromSlot 100, CA.ActiveUntilSlot 200]
        ]

keyHash :: CA.KeyHash
-- 59e0abc6751f4fb671eedbd64fbd35d24fb6526a516ee0861a45a928
keyHash =
    CA.KeyHash CA.Payment $
        BS.pack
            [ 0x59
            , 0xe0
            , 0xab
            , 0xc6
            , 0x75
            , 0x1f
            , 0x4f
            , 0xb6
            , 0x71
            , 0xee
            , 0xdb
            , 0xd6
            , 0x4f
            , 0xbd
            , 0x35
            , 0xd2
            , 0x4f
            , 0xb6
            , 0x52
            , 0x6a
            , 0x51
            , 0x6e
            , 0xe0
            , 0x86
            , 0x1a
            , 0x45
            , 0xa9
            , 0x28
            ]
