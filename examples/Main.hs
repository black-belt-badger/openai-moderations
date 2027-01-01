{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Data.Aeson (eitherDecode)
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
    [requestPath, replyPath] -> do
      request <- BL.readFile requestPath >>= either die pure . eitherDecode
      response <- BL.readFile replyPath >>= either die pure . decodeResponseFor request
      mapM_ printResult (zip [(1 :: Int)..] (responseResults response))
    _ -> die "Usage: replay REQUEST.json REPLY.json"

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
