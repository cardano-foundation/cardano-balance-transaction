{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Cardano.Balance.Tx.E2E.Devnet
Description : A private network of one @cardano-node@, made for one run

The genesis files and keys are made by @cardano-cli@ in a new temporary
directory. The node has no peers and listens on 127.0.0.1 only. The node
process and the directory are removed on every way out.
-}
module Cardano.Balance.Tx.E2E.Devnet
    ( Programs (..)
    , Devnet
    , devnetPParams
    , devnetTimeTranslation
    , withDevnet
    , queryUTxO
    , submit
    , awaitOutputs
    , showNodeLog
    ) where

import Cardano.Balance.Tx.Eras
    ( Conway
    )
import Cardano.Balance.Tx.TimeTranslation
    ( TimeTranslation
    , timeTranslationFromEpochInfo
    )
import Cardano.Balance.Tx.Tx
    ( PParams
    , Tx
    , serializeTx
    )
import Cardano.Ledger.Address
    ( Addr
    , serialiseAddr
    )
import Cardano.Ledger.Api.UTxO
    ( UTxO (..)
    )
import Cardano.Ledger.Binary
    ( decodeFull
    )
import Cardano.Ledger.Coin
    ( Coin (..)
    )
import Cardano.Ledger.Core
    ( TxOut
    , eraProtVerHigh
    )
import Cardano.Ledger.Shelley.Genesis
    ( ShelleyGenesis (..)
    , fromNominalDiffTimeMicro
    )
import Cardano.Ledger.TxIn
    ( TxId
    , TxIn (..)
    )
import Cardano.Slotting.EpochInfo
    ( fixedEpochInfo
    )
import Cardano.Slotting.Time
    ( SystemStart (..)
    , mkSlotLength
    )
import Control.Concurrent
    ( threadDelay
    )
import Control.Exception
    ( bracket
    , onException
    , uninterruptibleMask_
    )
import Control.Monad
    ( unless
    , void
    )
import Data.Aeson
    ( Value (..)
    , eitherDecodeFileStrict
    , encodeFile
    , object
    , (.=)
    )
import Data.Aeson.Key
    ( Key
    , fromString
    )
import Data.ByteArray.Encoding
    ( Base (..)
    , convertToBase
    )
import Data.Foldable
    ( for_
    )
import Data.Maybe
    ( fromMaybe
    , isJust
    )
import Data.Time.Clock.POSIX
    ( getPOSIXTime
    , posixSecondsToUTCTime
    )
import Data.Time.Format.ISO8601
    ( iso8601Show
    )
import Prelude
import System.Directory
    ( doesFileExist
    , getTemporaryDirectory
    , removePathForcibly
    )
import System.Exit
    ( ExitCode (..)
    )
import System.FilePath
    ( (</>)
    )
import System.IO
    ( IOMode (..)
    , hPutStrLn
    , stderr
    , withFile
    )
import System.Posix.Files
    ( ownerReadMode
    , setFileMode
    )
import System.Posix.Signals
    ( sigKILL
    , signalProcess
    )
import System.Posix.Temp
    ( mkdtemp
    )
import System.Process
    ( CreateProcess (..)
    , ProcessHandle
    , StdStream (..)
    , createProcess
    , getPid
    , getProcessExitCode
    , proc
    , terminateProcess
    , waitForProcess
    )
import System.Timeout
    ( timeout
    )

import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import qualified Data.Text as T

-- | Where the two programs are.
data Programs = Programs
    { cardanoNode :: FilePath
    , cardanoCli :: FilePath
    }

-- | A running network.
data Devnet = Devnet
    { devnetPParams :: PParams Conway
    -- ^ As the node reports them.
    , devnetTimeTranslation :: TimeTranslation
    -- ^ From the genesis file the node runs on.
    , devnetNode :: Node
    }

-- | The node process and what it takes to talk to it.
data Node = Node
    { nodeDirectory :: FilePath
    , nodeCli :: FilePath
    , nodeProcess :: ProcessHandle
    }

networkMagic :: String
networkMagic = "42"

{- | Run an action against a new network whose genesis also pays these
amounts to these addresses.
-}
withDevnet :: Programs -> [(Addr, Coin)] -> (Devnet -> IO a) -> IO a
withDevnet programs funds action =
    bracket createDirectory removePathForcibly $ \dir ->
        flip onException (showLogIn dir) $ do
            createGenesis programs dir funds
            timeTranslation <- readTimeTranslation dir
            withNode (cardanoNode programs) dir $ \process -> do
                let node = Node dir (cardanoCli programs) process
                awaitFirstBlock node
                pparams <- queryPParams node
                action $ Devnet pparams timeTranslation node
  where
    createDirectory = do
        tmp <- getTemporaryDirectory
        mkdtemp (tmp </> "balance-tx-e2e-")

--------------------------------------------------------------------------------
-- Genesis
--------------------------------------------------------------------------------

createGenesis :: Programs -> FilePath -> [(Addr, Coin)] -> IO ()
createGenesis programs dir funds = do
    execute
        dir
        (cardanoCli programs)
        [ "conway"
        , "genesis"
        , "create-testnet-data"
        , "--pools"
        , "1"
        , "--stake-delegators"
        , "1"
        , "--total-supply"
        , "30000000000000000"
        , "--delegated-supply"
        , "10000000000000000"
        , "--testnet-magic"
        , networkMagic
        , "--out-dir"
        , "."
        ]
        >>= either (fail . ("cannot create the genesis files: " <>)) pure
    -- Far enough ahead for the node to be up at the first slot.
    start <- (+ 3) . floor @_ @Integer <$> getPOSIXTime
    let startTime = posixSecondsToUTCTime (fromIntegral start)
    edit "shelley-genesis.json" $
        [ set ["systemStart"] (String (T.pack (iso8601Show startTime)))
        , set ["slotLength"] (Number 0.1)
        , set ["activeSlotsCoeff"] (Number 1)
        , -- The node can lag 3 * securityParam slots, 90 seconds here,
          -- and still make the next block.
          set ["securityParam"] (Number 300)
        , set ["epochLength"] (Number 3000)
        , set ["protocolParams", "protocolVersion", "major"] (Number 10)
        , set ["protocolParams", "protocolVersion", "minor"] (Number 0)
        , set ["protocolParams", "minFeeA"] (Number 44)
        , set ["protocolParams", "minFeeB"] (Number 155_381)
        ]
            <> [ set
                    [ "extraConfig"
                    , "initialFunds"
                    , "data"
                    , hexKey (serialiseAddr address)
                    ]
                    (Number (fromIntegral lovelace))
               | (address, Coin lovelace) <- funds
               ]
    edit
        "byron-genesis.json"
        [ set ["startTime"] (Number (fromIntegral start))
        , set ["protocolConsts", "k"] (Number 300)
        ]
    edit
        "conway-genesis.json"
        [set ["minFeeRefScriptCostPerByte"] (Number 15)]
    encodeFile (dir </> "config.json") nodeConfiguration
    encodeFile (dir </> "topology.json") topology
    for_ ["kes.skey", "vrf.skey", "opcert.cert"] $ \file ->
        setFileMode (dir </> poolKey file) ownerReadMode
  where
    edit file changes =
        eitherDecodeFileStrict @Value (dir </> file) >>= \case
            Left e -> fail $ "cannot read " <> file <> ": " <> e
            Right json ->
                encodeFile (dir </> file) $
                    foldl' (flip ($)) json changes
    hexKey = fromString . B8.unpack . convertToBase Base16

-- | Set the value at a path of object keys.
set :: [Key] -> Value -> Value -> Value
set [] new _ = new
set (k : ks) new old =
    Object $
        KeyMap.insert
            k
            (set ks new (fromMaybe Null (KeyMap.lookup k fields)))
            fields
  where
    fields = case old of
        Object o -> o
        _ -> mempty

poolKey :: FilePath -> FilePath
poolKey file = "pools-keys" </> "pool1" </> file

nodeConfiguration :: Value
nodeConfiguration =
    object $
        [ "Protocol" .= ("Cardano" :: String)
        , "ByronGenesisFile" .= ("byron-genesis.json" :: String)
        , "ShelleyGenesisFile" .= ("shelley-genesis.json" :: String)
        , "AlonzoGenesisFile" .= ("alonzo-genesis.json" :: String)
        , "ConwayGenesisFile" .= ("conway-genesis.json" :: String)
        , "DijkstraGenesisFile" .= ("dijkstra-genesis.json" :: String)
        , "RequiresNetworkMagic" .= ("RequiresMagic" :: String)
        , "LastKnownBlockVersion-Major" .= (10 :: Int)
        , "LastKnownBlockVersion-Minor" .= (0 :: Int)
        , "LastKnownBlockVersion-Alt" .= (0 :: Int)
        , "TraceOptions"
            .= object
                [ ""
                    .= object
                        [ "severity" .= ("Notice" :: String)
                        , "backends"
                            .= [ "Stdout HumanFormatUncoloured"
                                    :: String
                               ]
                        ]
                ]
        ]
            <> [ fork .= (0 :: Int)
               | fork <-
                    [ "TestShelleyHardForkAtEpoch"
                    , "TestAllegraHardForkAtEpoch"
                    , "TestMaryHardForkAtEpoch"
                    , "TestAlonzoHardForkAtEpoch"
                    , "TestBabbageHardForkAtEpoch"
                    , "TestConwayHardForkAtEpoch"
                    ]
               ]

-- | No peers of any kind.
topology :: Value
topology =
    object
        [ "bootstrapPeers" .= Null
        , "localRoots" .= ([] :: [Value])
        , "publicRoots" .= ([] :: [Value])
        , "useLedgerAfterSlot" .= (-1 :: Int)
        ]

readTimeTranslation :: FilePath -> IO TimeTranslation
readTimeTranslation dir =
    eitherDecodeFileStrict @ShelleyGenesis
        (dir </> "shelley-genesis.json")
        >>= \case
            Left e -> fail $ "cannot read the shelley genesis: " <> e
            Right genesis ->
                pure
                    $ timeTranslationFromEpochInfo
                        (SystemStart (sgSystemStart genesis))
                    $ fixedEpochInfo (sgEpochLength genesis)
                    $ mkSlotLength
                    $ fromNominalDiffTimeMicro
                    $ sgSlotLength genesis

--------------------------------------------------------------------------------
-- The node
--------------------------------------------------------------------------------

withNode :: FilePath -> FilePath -> (ProcessHandle -> IO a) -> IO a
withNode node dir use =
    withFile (dir </> "node.log") WriteMode $ \logFile ->
        running
            (isolated dir node arguments)
                { std_out = UseHandle logFile
                , std_err = UseHandle logFile
                }
            use
  where
    arguments =
        [ "run"
        , "--config"
        , "config.json"
        , "--topology"
        , "topology.json"
        , "--database-path"
        , "db"
        , -- Relative, so that a long temporary directory does not exceed
          -- the length a socket path can have.
          "--socket-path"
        , "node.sock"
        , "--host-addr"
        , "127.0.0.1"
        , "--port"
        , "0"
        , "--shelley-kes-key"
        , poolKey "kes.skey"
        , "--shelley-vrf-key"
        , poolKey "vrf.skey"
        , "--shelley-operational-certificate"
        , poolKey "opcert.cert"
        ]

{- | Start a program and act while it runs. On every way out it is sent
SIGTERM, then SIGKILL if it has not exited 10 seconds later, and reaped.
-}
running :: CreateProcess -> (ProcessHandle -> IO a) -> IO a
running process = bracket start stop
  where
    start = do
        (_, _, _, handle) <- createProcess process
        pure handle
    stop handle = uninterruptibleMask_ $ do
        terminateProcess handle
        stopped <- within 100 (isJust <$> getProcessExitCode handle)
        unless stopped $
            getPid handle >>= mapM_ (signalProcess sigKILL)
        void $ waitForProcess handle
    -- Check every 100 ms, this many times.
    within :: Int -> IO Bool -> IO Bool
    within 0 _ = pure False
    within n check =
        check >>= \case
            True -> pure True
            False -> threadDelay 100_000 >> within (n - 1) check

-- | Print the end of the node's log.
showNodeLog :: Devnet -> IO ()
showNodeLog = showLogIn . nodeDirectory . devnetNode

showLogIn :: FilePath -> IO ()
showLogIn dir = do
    exists <- doesFileExist (dir </> "node.log")
    if exists
        then do
            content <- B8.readFile (dir </> "node.log")
            let tailLines = reverse $ take 40 $ reverse $ B8.lines content
            hPutStrLn stderr "=== end of the node log ==="
            mapM_ (B8.hPutStrLn stderr) tailLines
        else hPutStrLn stderr "=== the node wrote no log ==="

--------------------------------------------------------------------------------
-- Talking to the node
--------------------------------------------------------------------------------

{- | A program run in the network's directory, without the caller's
environment.
-}
isolated :: FilePath -> FilePath -> [String] -> CreateProcess
isolated dir program arguments =
    (proc program arguments)
        { cwd = Just dir
        , env = Just []
        , close_fds = True
        , std_in = NoStream
        }

-- | Run a program to its end, giving what it printed if it fails.
execute :: FilePath -> FilePath -> [String] -> IO (Either String ())
execute dir program arguments = do
    let output = dir </> "command.log"
    code <- withFile output WriteMode $ \file ->
        running
            (isolated dir program arguments)
                { std_out = UseHandle file
                , std_err = UseHandle file
                }
            waitForProcess
    case code of
        ExitSuccess -> pure $ Right ()
        ExitFailure _ -> Left . B8.unpack <$> B8.readFile output

-- | A command that asks the node, over its socket.
ask :: Node -> [String] -> IO (Either String ())
ask node arguments =
    execute (nodeDirectory node) (nodeCli node) $
        ["conway"]
            <> arguments
            <> [ "--testnet-magic"
               , networkMagic
               , "--socket-path"
               , "node.sock"
               ]

{- | Repeat an observation until it gives a value, failing after a minute
or as soon as the node has exited.
-}
await :: Node -> String -> IO (Maybe a) -> IO a
await node what observe =
    timeout 60_000_000 loop >>= \case
        Just a -> pure a
        Nothing -> fail $ "no " <> what <> " after 60 seconds"
  where
    loop = do
        getProcessExitCode (nodeProcess node) >>= \case
            Just code ->
                fail $ "cardano-node exited with " <> show code
            Nothing -> pure ()
        observe >>= \case
            Just a -> pure a
            Nothing -> threadDelay 100_000 >> loop

-- | The node answers and has made a block.
awaitFirstBlock :: Node -> IO ()
awaitFirstBlock node =
    await node "block from the node" $ do
        answered <- ask node ["query", "tip", "--out-file", "tip.json"]
        case answered of
            Left _ -> pure Nothing
            Right () ->
                eitherDecodeFileStrict @Value
                    (nodeDirectory node </> "tip.json")
                    >>= \case
                        Right (Object tip)
                            | Just (Number block) <-
                                KeyMap.lookup "block" tip
                            , block >= 1 ->
                                pure (Just ())
                        _ -> pure Nothing

queryPParams :: Node -> IO (PParams Conway)
queryPParams node = do
    ask
        node
        ["query", "protocol-parameters", "--out-file", "pparams.json"]
        >>= either fail pure
    eitherDecodeFileStrict (nodeDirectory node </> "pparams.json")
        >>= either fail pure

-- | Every unspent output in the ledger at the node's tip.
queryUTxO :: Devnet -> IO (UTxO Conway)
queryUTxO Devnet{devnetNode = node} = do
    ask
        node
        [ "query"
        , "utxo"
        , "--whole-utxo"
        , "--output-cbor-bin"
        , "--out-file"
        , "utxo.cbor"
        ]
        >>= either fail pure
    bytes <- BS.readFile (nodeDirectory node </> "utxo.cbor")
    case decodeFull
        @(Map.Map TxIn (TxOut Conway))
        (eraProtVerHigh @Conway)
        (BL.fromStrict bytes) of
        Left e -> fail $ "cannot decode the node's UTxO: " <> show e
        Right utxo -> pure (UTxO utxo)

{- | Submit the bytes of 'serializeTx', giving the node's error if it
rejects them.
-}
submit :: Devnet -> Tx Conway -> IO (Either String ())
submit Devnet{devnetNode = node} tx = do
    encodeFile (nodeDirectory node </> "tx.signed") $
        object
            [ "type" .= ("Tx ConwayEra" :: String)
            , "description" .= ("" :: String)
            , "cborHex"
                .= B8.unpack (convertToBase Base16 (serializeTx tx))
            ]
    ask node ["transaction", "submit", "--tx-file", "tx.signed"]

{- | Wait until a block has put outputs of this transaction in the ledger,
and give every unspent output under its ID.
-}
awaitOutputs :: Devnet -> TxId -> IO (Map.Map TxIn (TxOut Conway))
awaitOutputs devnet txid =
    await (devnetNode devnet) ("output of " <> show txid <> " on chain") $ do
        UTxO utxo <- queryUTxO devnet
        let ofThisTx = Map.filterWithKey (\(TxIn i _) _ -> i == txid) utxo
        pure $ if Map.null ofThisTx then Nothing else Just ofThisTx
