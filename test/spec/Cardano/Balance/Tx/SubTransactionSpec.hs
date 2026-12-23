{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Cardano.Balance.Tx.SubTransactionSpec
Description : Transactions that carry sub-transactions

'balanceTx' refuses them by name, and the other operations leave the
sub-transactions as they were. The transactions were made with
@cardano-cli@, and the sub-transaction IDs are those under which the node
listed their outputs; see @test/data/dijkstra-nested@.
-}
module Cardano.Balance.Tx.SubTransactionSpec
    ( spec
    ) where

import Cardano.Balance.Tx.Balance
    ( ErrBalanceTx (..)
    , PartialTx (..)
    , StakeKeyDepositLookup (..)
    , TxFeeUpdate (..)
    , TxUpdate (..)
    , noTxUpdate
    , updateTx
    )
import Cardano.Balance.Tx.Eras
    ( Conway
    , Dijkstra
    )
import Cardano.Balance.Tx.Tx
    ( Tx
    , TxIn
    , deserializeTx
    , subTransactionIds
    )
import Cardano.Ledger.Api
    ( addrTxWitsL
    , bodyTxL
    , collateralInputsTxBodyL
    , feeTxBodyL
    , inputsTxBodyL
    , mkBasicTx
    , mkBasicTxBody
    , outputsTxBodyL
    , txIdTx
    , witsTxL
    )
import Cardano.Ledger.Api.UTxO
    ( UTxO (..)
    )
import Cardano.Ledger.Binary
    ( serialize'
    )
import Cardano.Ledger.Coin
    ( Coin (..)
    )
import Cardano.Ledger.Core
    ( eraProtVerLow
    )
import Cardano.Ledger.Dijkstra.TxBody
    ( subTransactionsTxBodyL
    )
import Cardano.Ledger.TxIn
    ( TxId
    )
import Control.Lens
    ( (%~)
    , (&)
    , (.~)
    , (^.)
    )
import Control.Monad
    ( forM_
    , unless
    , void
    )
import Data.List.NonEmpty
    ( NonEmpty (..)
    )
import Prelude
import System.FilePath
    ( (</>)
    )
import Test.Hspec
    ( Spec
    , beforeAll
    , describe
    , it
    , runIO
    , shouldBe
    , shouldSatisfy
    )
import Test.Utils.Balance
    ( adaOut
    , balance
    , balanceWithIndex
    , txIn
    )
import Test.Utils.Paths
    ( getTestData
    )
import Test.Utils.TextEnvelope
    ( decodeHex
    , readEnvelopeBytes
    )

import qualified Cardano.Balance.Tx.Primitive as W
import qualified Cardano.Balance.Tx.Primitive.Convert as Convert
import qualified Cardano.Ledger.TxIn as Ledger
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.Foldable as F
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Set.NonEmpty as NESet

spec :: Spec
spec = describe "sub-transaction" $ do
    severalChildren <- runIO $ load "nested-parent" ("rich" :| ["plain"])
    oneChild <- runIO $ load "no-outputs-parent" ("plain" :| [])

    forM_ [severalChildren, oneChild] $ \(name, parent, childIds) ->
        describe name $ do
            it "has the sub-transaction IDs the node lists outputs under" $
                subTransactionIds parent `shouldBe` Set.fromList (F.toList childIds)

            -- The error is the probe: an index that fails when read.
            it "is refused without reading the wallet index" $ do
                let partialTx =
                        PartialTx
                            parent
                            mempty
                            []
                            (StakeKeyDepositMap mempty)
                            mempty
                void
                    ( balanceWithIndex
                        (error "the wallet index was read")
                        partialTx
                    )
                    `shouldBe` Left (refusal childIds)

            forM_ (situations parent) $ \(situation, partialTx, wallet, other) -> do
                describe situation $ do
                    it "is refused, naming the sub-transactions" $
                        void (balance wallet partialTx)
                            `shouldBe` Left (refusal childIds)

                    -- Without the sub-transactions, the same input shows
                    -- the situation is the one described.
                    it "would otherwise not be refused for them" $
                        void (balance wallet (childless partialTx))
                            `shouldSatisfy` other

    let (_, parent, _) = severalChildren

    it "has none in a transaction without them" $
        subTransactionIds (mkBasicTx mkBasicTxBody :: Tx Dijkstra)
            `shouldBe` mempty

    it "has none in Conway" $
        subTransactionIds (mkBasicTx mkBasicTxBody :: Tx Conway)
            `shouldBe` mempty

    describe "updateTx" $ do
        childBytes <-
            runIO $
                mapM
                    (\c -> readEnvelopeBytes (nested ("child-" <> c <> ".signed.json")))
                    ["rich", "plain"]
        let update =
                noTxUpdate
                    { extraInputs = Set.singleton (W.TxIn (B8.replicate 32 '1') 0)
                    , extraOutputs =
                        [ Convert.fromDijkstraTxOut (adaOut 2_000_000)
                        ]
                    , feeUpdate = UseNewTxFee (W.Coin 1_234_567)
                    }
            unsigned = parent & witsTxL . addrTxWitsL .~ mempty
        beforeAll (either (fail . show) pure (updateTx unsigned update)) $ do
            it "changes the parent" $ \updated -> do
                updated ^. bodyTxL . feeTxBodyL `shouldBe` Coin 1_234_567
                Set.size (updated ^. bodyTxL . inputsTxBodyL) `shouldBe` 2
                length (updated ^. bodyTxL . outputsTxBodyL) `shouldBe` 3

            let (_, _, childIds) = severalChildren
            it "keeps the IDs and their order, which is not the order of the IDs" $ \updated -> do
                map txIdTx (children updated) `shouldBe` F.toList childIds
                F.toList childIds
                    `shouldSatisfy` (/= Set.toList (Set.fromList (F.toList childIds)))

            it "keeps the bytes of each sub-transaction" $ \updated ->
                map (serialize' (eraProtVerLow @Dijkstra)) (children updated)
                    `shouldBe` childBytes
  where
    children tx = F.toList (tx ^. bodyTxL . subTransactionsTxBodyL)

    childless partialTx@PartialTx{tx} =
        partialTx
            { tx = tx & bodyTxL . subTransactionsTxBodyL .~ mempty
            }

    refusal = ErrBalanceTxSubTransactionsNotSupported . NESet.fromList

nested :: FilePath -> FilePath
nested name = $(getTestData) </> "dijkstra-nested" </> name

-- | A parent transaction with the IDs the node gave its sub-transactions.
load
    :: String
    -> NonEmpty String
    -> IO (String, Tx Dijkstra, NonEmpty TxId)
load name childNames = do
    bytes <- readEnvelopeBytes (nested (name <> ".signed.json"))
    ids <- mapM readId childNames
    pure (name, deserializeTx bytes, ids)
  where
    readId child = do
        hex <- BS.readFile (nested (child <> ".id"))
        tid <- either fail pure (decodeHex (B8.takeWhile (/= '\n') hex))
        unless (BS.length tid == 32) $
            fail (child <> ".id: not a transaction ID")
        let Ledger.TxIn i _ = txIn tid 0
        pure i

{- | The parent as a partial transaction in situations in which balancing
has other reasons to fail, with what balancing says of the same parent
without its sub-transactions.
-}
situations
    :: Tx Dijkstra
    -> [ ( String
         , PartialTx Dijkstra
         , UTxO Dijkstra
         , Either (ErrBalanceTx Dijkstra) () -> Bool
         )
       ]
situations parent =
    [
        ( "when nothing else is wrong"
        , partial unsigned resolved
        , wallet
        , (== Right ())
        )
    ,
        ( "with collateral inputs"
        , partial
            (unsigned & bodyTxL . collateralInputsTxBodyL .~ Set.singleton other)
            resolved
        , wallet
        , (== Left ErrBalanceTxExistingCollateral)
        )
    ,
        ( "with unresolved inputs"
        , partial unsigned mempty
        , wallet
        , \case
            Left (ErrBalanceTxUnresolvedInputs _) -> True
            _ -> False
        )
    ,
        ( "with an empty UTxO index"
        , partial (unsigned & bodyTxL . inputsTxBodyL %~ const mempty) mempty
        , mempty
        , (== Left ErrBalanceTxUnableToCreateInput)
        )
    ,
        ( "with key witnesses"
        , partial parent resolved
        , wallet
        , (== Left (ErrBalanceTxExistingKeyWitnesses 1))
        )
    ]
  where
    partial t extra =
        PartialTx t extra [] (StakeKeyDepositMap mempty) mempty
    unsigned = parent & witsTxL . addrTxWitsL .~ mempty
    resolved =
        UTxO $
            Map.fromList
                [ (i, adaOut 10_000_000_000)
                | i <- F.toList (parent ^. bodyTxL . inputsTxBodyL)
                ]
    other :: TxIn
    other = txIn (B8.replicate 32 '2') 0
    wallet =
        UTxO $
            Map.singleton (txIn (B8.replicate 32 '1') 0) (adaOut 10_000_000_000)
