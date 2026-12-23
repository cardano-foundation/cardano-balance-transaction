{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}

{- |
Module      : Main
Description : End-to-end tests against a local @cardano-node@

Takes the paths of @cardano-node@ and @cardano-cli@. Every way of not
running all cases to success ends with a failing exit code: a missing
program, a node which does not start or exits, a failing case, a signal
and the time limit of the whole run, 270 seconds, to which stopping the
programs can add.
-}
module Main (main) where

import Cardano.Balance.Tx.E2E.BalanceSpec
    ( keyAddress
    , newKey
    , numberOfCases
    , spec
    )
import Cardano.Balance.Tx.E2E.Devnet
    ( Programs (..)
    , showNodeLog
    , withDevnet
    )
import Cardano.Ledger.Coin
    ( Coin (..)
    )
import Control.Concurrent
    ( myThreadId
    )
import Control.Exception
    ( AsyncException (..)
    , throwTo
    )
import Control.Monad
    ( forM_
    , unless
    )
import Data.IORef
    ( modifyIORef'
    , newIORef
    , readIORef
    )
import Prelude
import System.Environment
    ( getArgs
    )
import System.Exit
    ( die
    , exitFailure
    )
import System.IO
    ( BufferMode (..)
    , hPutStrLn
    , hSetBuffering
    , stderr
    , stdout
    )
import System.Posix.Signals
    ( Handler (..)
    , installHandler
    , sigHUP
    , sigINT
    , sigTERM
    )
import System.Timeout
    ( timeout
    )
import Test.Hspec
    ( around_
    )
import Test.Hspec.Core.Runner
    ( Summary (..)
    , defaultConfig
    , runSpec
    )

main :: IO ()
main = do
    hSetBuffering stdout LineBuffering
    programs <-
        getArgs >>= \case
            [node, cli] -> pure (Programs node cli)
            _ -> die "usage: e2e CARDANO_NODE CARDANO_CLI"
    -- Turn signals into an exception, so that the node is stopped and its
    -- directory removed.
    mainThread <- myThreadId
    forM_ [sigINT, sigTERM, sigHUP] $ \signal ->
        installHandler
            signal
            (Catch (throwTo mainThread UserInterrupt))
            Nothing
    funder <- newKey
    let funds = [(keyAddress funder, Coin 1_000_000_000_000)]
    finished <-
        timeout 270_000_000 $
            withDevnet programs funds $
                \devnet -> do
                    -- A pending case is an example too, so count the cases
                    -- which ran to success.
                    completed <- newIORef (0 :: Int)
                    let counting example =
                            example >> modifyIORef' completed (+ 1)
                    summary <-
                        runSpec
                            (around_ counting (spec devnet funder))
                            defaultConfig
                    ran <- readIORef completed
                    unless (ran == numberOfCases)
                        $ hPutStrLn stderr
                        $ show ran
                            <> " of "
                            <> show numberOfCases
                            <> " cases ran to success"
                    let passed =
                            ran == numberOfCases
                                && summaryFailures summary == 0
                    unless passed $ showNodeLog devnet
                    pure passed
    case finished of
        Just True -> pure ()
        Just False -> exitFailure
        Nothing ->
            die
                "the run exceeded its time limit of 270 seconds, before the\
                \ time it took to stop the programs"
