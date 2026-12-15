{-# LANGUAGE TypeApplications #-}
module Diagram (module Diagram) where

import System.IO
    ( BufferMode(NoBuffering),
      IOMode(ReadMode),
      hSetBuffering,
      stdout,
      openFile,
      hFileSize )
import qualified Options.Applicative as Opts
import Options.Applicative
    ( Parser,
      argument,
      metavar,
      help,
      optional,
      option,
      auto,
      long,
      short,
      execParser,
      info,
      (<**>),
      helper,
      fullDesc,
      progDesc,
      header )

import qualified System.Random as R

import Control.Monad
import Control.Monad.Trans.Random.Lazy (evalRand,evalRandT)
import Control.Monad.Random.Class (MonadRandom(getRandom))
import Control.Monad.State.Strict

import Data.Word (Word64)
import qualified Streaming.ByteString as Q

import qualified Diagram.StringState as SS
import qualified Diagram.Search as Search

import Diagram.Progress (withPB)

data Options = Options
  { optFilename :: !FilePath
  , optSeed     :: !(Maybe Word64)
  } deriving (Show)

optionsParser :: Parser Options
optionsParser = Options
  <$> argument Opts.str
  ( metavar "FILENAME"
    <> help "Input text file" )
  <*> optional
  (option auto
    ( long "seed"
      <> short 's'
      <> metavar "SEED"
      <> help "Set random seed" ))

main :: IO ()
main = do
  hSetBuffering stdout NoBuffering
  putStrLn "This is diagram"
  opts <- execParser $ info (optionsParser <**> helper)
    ( fullDesc
      <> progDesc "Chunking with joints and unions"
      <> header "diagram" )

  -- Random won't let you inspect seed at init or deconstruct to seed,
  -- so we manually gen a StdGen seed based on a random StdGen
  seed <- case optSeed opts of
    Just sd -> return sd
    Nothing -> evalRand getRandom <$> R.initStdGen
  let stdGen = R.mkStdGen64 seed
  putStr "Using seed: " >> print seed

  -- read file
  h <- openFile (optFilename opts) ReadMode
  bigN <- fromInteger @Int <$> hFileSize h
  ss <- SS.fromBytes bigN $
        withPB bigN "Gathering joint counts and positions in the string" $
        Q.unpack $ Q.fromHandle h

  -- str <- D.toList dly
  -- putStrLn "String: " >> print str
  -- putStrLn ""

  void $ flip evalRandT stdGen $ do -- go
    Search.init ss >>= runStateT (forever Search.rerun)
