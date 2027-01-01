{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Exception (IOException, catch)
import Data.Aeson (eitherDecode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.List.NonEmpty as NE
import qualified Data.Text.IO as T
import OpenAI.Moderations
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["replay", requestPath, replyPath] -> replay requestPath replyPath
    _ -> die "Usage: moderation-demo replay REQUEST.json REPLY.json"

replay :: FilePath -> FilePath -> IO ()
replay requestPath replyPath = do
  requestBytes <- readInput requestPath
  request <- either (const (die "Invalid moderation request")) pure (eitherDecode requestBytes)
  replyBytes <- readInput replyPath
  response <- either (const (die "Invalid moderation reply")) pure (decodeResponseFor request replyBytes)
  mapM_ printResult (zip [(1 :: Int)..] (responseResults response))

readInput :: FilePath -> IO BL.ByteString
readInput path = (BL.fromStrict <$> BS.readFile path) `catch` unreadable
  where
    unreadable :: IOException -> IO BL.ByteString
    unreadable _ = die "Could not read moderation file"

printResult :: (Int, Result) -> IO ()
printResult (index, result) = do
  putStrLn ("Result " ++ show index ++ " (flagged " ++ show (resultFlagged result) ++ ")")
  mapM_ printCategory (resultCategories result)

printCategory :: Category -> IO ()
printCategory category = do
  T.putStr (categoryName category)
  putStr " "
  case categoryApplicability category of
    Unsupported -> putStrLn "unsupported"
    AppliesTo types -> T.putStrLn (foldMap id (NE.intersperse " " types))
