{-# LANGUAGE CPP #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Main where

import Hydra.Prelude hiding (fromList, intercalate)

#ifndef mingw32_HOST_OS
import Control.Concurrent (mkWeakThreadId)
import Control.Exception (AsyncException (UserInterrupt), throwTo)
import GHC.Weak (deRefWeak)
import System.Posix.Signals qualified as Signals
#else
import GHC.IO.Encoding (setLocaleEncoding)
import System.IO (hSetEncoding, utf8)
#endif
import Control.Tracer.JSON (Verbosity (..))
import Data.ByteString (intercalate)
import Data.List (stripPrefix)
import Hydra.Cardano.Api (serialiseToRawBytesHex)
import Hydra.Chain.Blockfrost (runBlockfrostBackend)
import Hydra.Chain.Direct (runDirectBackend)
import Hydra.Chain.ScriptRegistry (publishHydraScripts)
import Hydra.Config (loadConfig)
import Hydra.Node.Run (run)
import Hydra.Node.Util (readKeyPair)
import Hydra.Options (
  ChainBackendOptions (..),
  Command (GenHydraKey, Publish, Run),
  PublishOptions (..),
  RunOptions (..),
  applyRunOptionsOverrides,
  parseHydraCommandFromArgsWith,
  parseRunOptionsOverridesWith,
  subcommandNames,
 )
import Hydra.Utils (genHydraKeys)
import System.IO (hPutStrLn)

main :: IO ()
main = do
  initialisePlatform
  args <- getArgs
  -- Strip --config FILE before optparse sees the args so that it is always
  -- accepted (even when used alongside subcommands) and appears correctly in
  -- --help via the configFileParser added to runOptionsParser.
  strippedArgs <- stripConfigFlag args
  command <- case findConfigFlag args of
    Nothing -> do
      -- Warn if the user passed --config with a subcommand, where it is ignored.
      when (any isConfigArg args && any (`elem` subcommandNames) args) $
        hPutStrLn stderr "Warning: --config is not used with subcommands and will be ignored."
      parseHydraCommandFromArgsWith strippedArgs
    Just configFile -> do
      hPutStrLn stderr $ "Loading configuration from " <> configFile
      baseOpts <- loadConfig configFile
      overrides <- parseRunOptionsOverridesWith strippedArgs
      merged <- either die pure $ applyRunOptionsOverrides baseOpts overrides
      pure $ Run merged
  case command of
    Run options ->
      run (identifyNode options)
        `catch` \(SomeException e) -> die $ displayException e
    Publish options ->
      publish options
        `catch` \(SomeException e) -> die $ displayException e
    GenHydraKey outputFile ->
      either (die . show) pure =<< genHydraKeys outputFile
 where
  publish PublishOptions{chainBackendOptions, publishSigningKey} = do
    (_, sk) <- readKeyPair publishSigningKey
    txIds <- case chainBackendOptions of
      Direct directOptions ->
        runDirectBackend directOptions $ publishHydraScripts sk
      Blockfrost blockfrostOptions ->
        runBlockfrostBackend blockfrostOptions $ publishHydraScripts sk
    putBSLn $ intercalate "," (serialiseToRawBytesHex <$> txIds)

-- | Configure console encoding on Windows and SIGTERM handling on Unix.
initialisePlatform :: IO ()
#ifdef mingw32_HOST_OS
initialisePlatform = do
  -- Windows code pages may not represent the Unicode help banner.
  -- Console interrupts are handled by the RTS.
  setLocaleEncoding utf8
  mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr]
#else
initialisePlatform = do
  -- Handle SIGTERM like SIGINT, following:
  -- https://github.com/IntersectMBO/cardano-node/commit/ce26b8e6e5b2ccda123f04c224036be44529b97e
  -- Similar implementation to the RTS's handling of SIGINT (see GHC's
  -- https://gitlab.haskell.org/ghc/ghc/-/blob/master/libraries/base/GHC/TopHandler.hs).
  runThreadIdWk <- mkWeakThreadId =<< myThreadId
  _ <-
    Signals.installHandler
      Signals.sigTERM
      ( Signals.CatchOnce $ do
          runThreadIdMay <- deRefWeak runThreadIdWk
          forM_ runThreadIdMay (`throwTo` UserInterrupt)
      )
      Nothing
  pure ()
#endif

identifyNode :: RunOptions -> RunOptions
identifyNode opt@RunOptions{verbosity = Verbose "HydraNode", nodeId} = opt{verbosity = Verbose $ "HydraNode-" <> show nodeId}
identifyNode opt = opt

-- | True if this argument is a @--config@ flag in either @--config FILE@ or
-- @--config=FILE@ form.
isConfigArg :: String -> Bool
isConfigArg a = a == "--config" || isJust (stripPrefix "--config=" a)

-- | Scan CLI args for @--config FILE@ or @--config=FILE@ outside of any
-- subcommand. Returns the config file path if found.
findConfigFlag :: [String] -> Maybe FilePath
findConfigFlag args
  | any (`elem` subcommandNames) args = Nothing
  | otherwise = go args
 where
  go :: [String] -> Maybe FilePath
  go [] = Nothing
  go ("--config" : fp : _)
    | looksLikeFlag fp = Nothing
    | otherwise = Just fp
  go (arg : rest)
    | Just fp <- stripPrefix "--config=" arg = Just fp
    | otherwise = go rest

-- | Remove @--config FILE@ or @--config=FILE@ from a list of arguments.
-- Dies with a helpful error if @--config@ is given without a value (or with
-- another flag as its value).
stripConfigFlag :: [String] -> IO [String]
stripConfigFlag [] = pure []
stripConfigFlag ["--config"] =
  die "--config requires a FILE argument."
stripConfigFlag ("--config" : v : rest)
  | looksLikeFlag v =
      die $ "--config requires a FILE argument; got '" <> v <> "' which looks like a flag."
  | otherwise = stripConfigFlag rest
stripConfigFlag (arg : rest)
  | Just _ <- stripPrefix "--config=" arg = stripConfigFlag rest
  | otherwise = (arg :) <$> stripConfigFlag rest

-- | Does this argument look like a flag (starts with @--@)?
looksLikeFlag :: String -> Bool
looksLikeFlag s = "--" `isPrefixOf` s
