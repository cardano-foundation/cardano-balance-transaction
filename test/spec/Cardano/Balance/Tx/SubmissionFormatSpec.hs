{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Cardano.Balance.Tx.SubmissionFormatSpec
Description : The bytes a wallet submits

'serializeTx' writes the format a node accepts from a wallet, and
'deserializeTx' reads it. Expected bytes come from transactions written
by @cardano-cli@ and from what the previous release wrote for the signed
transaction fixtures, never from a round trip alone.
-}
module Cardano.Balance.Tx.SubmissionFormatSpec
    ( spec
    ) where

import Cardano.Balance.Tx.Eras
    ( Conway
    , Dijkstra
    , IsRecentEra
    )
import Cardano.Balance.Tx.Tx
    ( Tx
    , deserializeTx
    , serializeTx
    )
import Cardano.Ledger.Api
    ( auxDataTxL
    , bodyTxL
    , witsTxL
    )
import Cardano.Ledger.BaseTypes
    ( StrictMaybe (..)
    )
import Cardano.Ledger.Hashes
    ( originalBytes
    )
import Control.Exception
    ( evaluate
    )
import Control.Lens
    ( (^.)
    )
import Control.Monad
    ( forM_
    )
import Data.ByteString
    ( ByteString
    )
import Data.List
    ( sort
    )
import Prelude
import System.Directory
    ( listDirectory
    )
import System.FilePath
    ( takeExtension
    , (</>)
    )
import Test.Hspec
    ( Spec
    , anyErrorCall
    , describe
    , it
    , runIO
    , shouldBe
    , shouldThrow
    )
import Test.Utils.Paths
    ( getTestData
    )
import Test.Utils.TextEnvelope
    ( decodeHex
    , readEnvelopeBytes
    )

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8

spec :: Spec
spec = describe "submission format" $ do
    describe "Dijkstra, written by cardano-cli" $
        forM_ ["nested-parent", "metadata-tx"] $ \name ->
            it ("reads and re-writes " <> name) $ do
                bytes <- readEnvelopeBytes (cliTx name)
                serializeTx (deserializeTx @Dijkstra bytes) `shouldBe` bytes

    describe "Dijkstra, as written by the previous release" $ do
        previous <- runIO readPreviousRelease
        it "has expected bytes for each signed fixture it could read" $ do
            fixtures <- listDirectory ($(getTestData) </> "signedTxs")
            sort (map fst previous)
                `shouldBe` sort
                    [ f
                    | f <- fixtures
                    , takeExtension f == ".cbor"
                    , f `notElem` unreadable
                    ]
        forM_ previous $ \(name, expected) ->
            it name $ do
                bytes <- BS.readFile ($(getTestData) </> "signedTxs" </> name)
                serializeTx (deserializeTx @Dijkstra bytes)
                    `shouldBe` expected

    describe "Conway, other forms of a transaction" $
        forM_ ["0.cbor", "141.cbor"] $ \name -> do
            let load = do
                    bytes <- BS.readFile ($(getTestData) </> "signedTxs" </> name)
                    let (body, wits, aux) =
                            parts (deserializeTx @Conway bytes)
                    BS.concat [list4, body, wits, true, aux] `shouldBe` bytes
                    pure (bytes, body, wits, aux)

            it ("keeps a false validity flag of " <> name) $ do
                (_, body, wits, aux) <- load
                let invalid = BS.concat [list4, body, wits, false, aux]
                serializeTx (deserializeTx @Conway invalid)
                    `shouldBe` invalid

            it ("reads the three-element " <> name <> " as valid") $ do
                (bytes, body, wits, aux) <- load
                let three = BS.concat [list3, body, wits, aux]
                serializeTx (deserializeTx @Conway three) `shouldBe` bytes

    describe "Dijkstra, other forms of a transaction" $
        forM_ ["nested-parent", "metadata-tx"] $ \name -> do
            let load = do
                    bytes <- readEnvelopeBytes (cliTx name)
                    let (body, wits, aux) =
                            parts (deserializeTx @Dijkstra bytes)
                    BS.concat [list3, body, wits, aux] `shouldBe` bytes
                    pure (bytes, body, wits, aux)

            it ("reads the legacy four-element " <> name) $ do
                (bytes, body, wits, aux) <- load
                let legacy = BS.concat [list4, body, wits, true, aux]
                serializeTx (deserializeTx @Dijkstra legacy) `shouldBe` bytes

            it ("refuses a legacy " <> name <> " marked invalid") $ do
                (_, body, wits, aux) <- load
                refused $ BS.concat [list4, body, wits, false, aux]

            it ("refuses the block format of " <> name) $ do
                (_, body, wits, aux) <- load
                refused $ BS.concat [list4, body, wits, aux, true]
                refused $ BS.concat [list4, body, wits, aux, false]

            it ("refuses " <> name <> " of the wrong length") $ do
                (_, body, wits, aux) <- load
                refused $ BS.concat [list2, body, wits]
                refused $ BS.concat [list5, body, wits, true, aux, true]

            it ("refuses " <> name <> " followed by another byte") $ do
                (bytes, _, _, _) <- load
                refused $ bytes <> BS.singleton 0
  where
    -- The previous release could not read these as Dijkstra transactions.
    unreadable = ["116.cbor", "117.cbor", "118.cbor", "42.cbor"]

    cliTx name =
        $(getTestData) </> "dijkstra-nested" </> (name <> ".signed.json")

    refused bytes =
        evaluate (deserializeTx @Dijkstra bytes) `shouldThrow` anyErrorCall

    -- The CBOR headers of arrays of two to five elements, and the booleans.
    list2 = BS.singleton 0x82
    list3 = BS.singleton 0x83
    list4 = BS.singleton 0x84
    list5 = BS.singleton 0x85
    false = BS.singleton 0xf4
    true = BS.singleton 0xf5

-- | The body, witnesses and auxiliary data as they were read.
parts
    :: (IsRecentEra era)
    => Tx era
    -> (ByteString, ByteString, ByteString)
parts tx =
    ( originalBytes (tx ^. bodyTxL)
    , originalBytes (tx ^. witsTxL)
    , case tx ^. auxDataTxL of
        SNothing -> BS.singleton 0xf6
        SJust aux -> originalBytes aux
    )

{- | What the previous release (ledger 95b369053f) wrote for each signed
transaction fixture it could read as a Dijkstra transaction: one line per
fixture, with its file name and the bytes.
-}
readPreviousRelease :: IO [(FilePath, ByteString)]
readPreviousRelease = do
    ls <-
        B8.lines
            <$> BS.readFile
                ($(getTestData) </> "submission-format" </> "dijkstra-previous.txt")
    mapM readRow ls
  where
    readRow row = case B8.words row of
        [name, hex]
            | Right bytes <- decodeHex hex -> pure (B8.unpack name, bytes)
        _ -> fail $ "malformed row: " <> take 60 (B8.unpack row)
