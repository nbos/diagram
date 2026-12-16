{-# LANGUAGE TypeApplications #-}
module Diagram (module Diagram) where

import System.IO
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeBaseName)
import qualified System.Random as R

import qualified Options.Applicative as Opts
import Options.Applicative
  ( Parser, argument, metavar, help, optional, option, auto, long,
    short, execParser, info, (<**>), helper, fullDesc, header )

import Control.Monad
import Control.Monad.Trans.Random.Lazy (evalRand,evalRandT)
import Control.Monad.Random.Class (MonadRandom(getRandom))
import Control.Monad.State.Strict (StateT(runStateT))

import Data.Word
import Data.Time.LocalTime
import Data.Time.Format (formatTime, defaultTimeLocale)

import qualified Diagram.Search as Search
import qualified Diagram.StringState as SS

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
  hSetBuffering stdout LineBuffering
  putStrLn "This is diagram"
  opts <- execParser $ info (optionsParser <**> helper)
    ( fullDesc
      <> header "diagram" )

  seed <- case optSeed opts of
    Just sd -> return sd
    Nothing -> fromIntegral . evalRand (getRandom @_ @Word32) <$> R.initStdGen
  let stdGen = R.mkStdGen64 seed
  putStr "Using seed: " >> print seed

  let filename = optFilename opts
  csvHandle <- do
    createDirectoryIfMissing True "data"
    currentTime <- getZonedTime
    let timestamp = formatTime defaultTimeLocale "%Y%m%d-%H%M%S" currentTime
        logFilePath = "data/" ++ timestamp ++ '-':takeBaseName filename ++ '-':show seed
                      ++ ".csv"
    h <- openFile logFilePath WriteMode
    hSetBuffering h LineBuffering
    return h

  ss <- SS.fromHandle =<< openFile filename ReadMode

  void $ flip evalRandT stdGen $ do
    Search.init csvHandle ss >>= runStateT (forever Search.rerun)
