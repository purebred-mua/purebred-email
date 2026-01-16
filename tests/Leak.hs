{-# LANGUAGE OverloadedStrings #-}

{-

To output the event log, compile with profiling and
@-rtsopts=all@, then run with
@+RTS -l-aug -hc -P -s -pj -RTS@.

Then use @eventlog2html@ to convert the event log into an HTML file
that visualises the heap profile.

-}

module Main (main) where

import Data.MIME
import Control.Exception
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as L

main :: IO ()
main = do
  let
    (fiveMB, _) = B.unfoldrN (5 * 1024 * 1024) (\a -> Just (a, a + 1)) 0
    mimeBS =
      L.toStrict . renderMessage
      $ createAttachment "application/octet-stream" Nothing fiveMB
  _ <- evaluate fiveMB
  _ <- evaluate mimeBS
  pure ()
