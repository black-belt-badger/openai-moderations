module Main (main) where

import Control.Monad (forM_, unless)
import System.Directory (makeAbsolute)
import System.Exit (ExitCode(..))
import System.Process (proc, readCreateProcessWithExitCode, CreateProcess(cwd))

main :: IO ()
main = do
  forM_ ["text", "batch", "mixed", "image"] $ \name -> do
    expected <- readFile (fixture name "-reply.golden")
    actual <- replay (fixture name "-request.json") (fixture name "-reply.json")
    check name (ExitSuccess, expected, "") actual
  let failure = (ExitFailure 1, "", "Invalid moderation reply\n")
  replay (fixture "batch" "-request.json") (fixture "text" "-reply.json")
    >>= check "wrong cardinality" failure
  replay (fixture "text" "-request.json") (fixture "truncated" "-reply.json")
    >>= check "truncated JSON" failure
  replay (fixture "invalid" "-request.json") (fixture "text" "-reply.json")
    >>= check "malformed request" (ExitFailure 1, "", "Invalid moderation request\n")
  putStrLn "Passed 4 full replay goldens and 3 redacted failures"

fixture :: String -> String -> FilePath
fixture name suffix = "test/fixtures/" ++ name ++ suffix

replay :: FilePath -> FilePath -> IO (ExitCode, String, String)
replay request reply = do
  requestPath <- makeAbsolute request
  replyPath <- makeAbsolute reply
  readCreateProcessWithExitCode
    (proc "moderation-demo" ["replay", requestPath, replyPath]) { cwd = Just "/" } ""

check :: (Eq a) => String -> a -> a -> IO ()
check label expected actual = unless (actual == expected) (fail label)
