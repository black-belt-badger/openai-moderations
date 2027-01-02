{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.List.NonEmpty (NonEmpty(..))
import OpenAI.Moderations
import OpenAI.Moderations.Client
import System.Environment (getArgs)
import System.Exit (die)
import Text.Read (readMaybe)

main :: IO ()
main = do
  args <- getArgs
  port <- case args of
    [value] | Just portNumber <- readMaybe value -> pure portNumber
    _ -> die "usage: moderation-client-example LOOPBACK_PORT"
  client <- loopbackClient port 30000000 >>= maybe (die "invalid loopback port") pure
  let input = Multimodal (textPart "A dot" :|
        [imagePart "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII="])
  request <- either die pure (mkRequest input (Just "omni-moderation-latest"))
  result <- submit client request
  response <- either (die . show) pure result
  print (map resultFlagged (responseResults response))
