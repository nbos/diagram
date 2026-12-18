{-# LANGUAGE OverloadedStrings, LambdaCase #-}
module Diagram.Progress (module Diagram.Progress) where

import qualified Data.Text.Lazy as Text
import System.ProgressBar

import Data.Bits
import Streaming
import qualified Streaming.Prelude as S

withPB :: MonadIO m => Int -> String -> Stream (Of a) m r -> Stream (Of a) m r
withPB n message str0 = do
  pb <- lift $ liftIO $ newPB n message
  if n < 2000 then S.mapM (\a -> liftIO (incPB pb) >> return a) str0
    else
    let sz = pow2LE $ n `div` 1000
        go str = do rest <- S.splitAt (sz - 1) str
                    (lift (S.next rest) >>=) $ \case
                      Left r -> return r
                      Right (a,rest') -> liftIO (incProgress pb sz)
                                         >> S.yield a
                                         >> go rest'
    in go str0
{-# SPECIALIZE withPB :: Int -> String -> Stream (Of a) IO r ->
                         Stream (Of a) IO r #-}

-- | Increment ProgressBar by 1
incPB :: ProgressBar () -> IO ()
incPB pb = incProgress pb 1

-- | Create a new ProgressBar given amount of work to do and a label
newPB :: Int -> String -> IO (ProgressBar ())
newPB n message = newProgressBar style 10 (Progress 0 n ())
  where
    width = 70 -- lower if using a smaller window
    nLen = length $ show n
    exactLen = 2*nLen + 1
    message' = padOrTruncate (width - exactLen) message
    style = defStyle
      { stylePrefix = msg (Text.pack message' <> " ") <> exact
                      <> msg " " <> percentage
                   -- <> msg " ETA: " <> remainingTime renderDuration "00"
                   -- <> msg " DUR: " <> elapsedTime renderDuration
      , stylePostfix = mempty
      , styleDone = '#'
      , styleCurrent = '#'
      , styleTodo = '-'
      , styleOnComplete = Clear }

padOrTruncate :: Int -> String -> String
padOrTruncate width str = case compare len width of
  EQ -> str
  LT -> str ++ replicate (width - len) ' '
  GT | width <= 3 -> take width (replicate width '.')
     | otherwise -> take (width - 3) str ++ "..."
  where len = length str

pow2LE :: Int -> Int
pow2LE n | n < 1 = 1
         | otherwise = bit $ finiteBitSize n - countLeadingZeros n - 1
