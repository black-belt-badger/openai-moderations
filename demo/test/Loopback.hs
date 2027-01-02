{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import OpenAI.Moderations.Client (Failure(..), loopbackClient, openAIClient, submitJSON)
import Control.Concurrent.MVar
import Control.Exception (finally)
import Control.Monad (forM_, unless)
import Data.Aeson hiding (Result)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString as BS
import Data.ByteString.Builder (lazyByteString)
import Data.IORef
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types
import qualified Network.Wai as Wai
import Network.Wai.Handler.Warp (testWithApplication)
import OpenAI.Moderations
import System.Environment (unsetEnv)
import System.Timeout (timeout)

main :: IO ()
main = do
  mapM_ unsetEnv ["OPENAI_API_KEY", "OPENAI_RUN_LIVE"]
  manager <- HTTP.newManager HTTP.defaultManagerSettings
  check "empty credentials rejected" (isMissing (openAIClient manager ""))
  check "header line break rejected" (isMissing (openAIClient manager "token\r\n"))
  badPort <- loopbackClient 65536 30000000
  check "invalid port rejected" (isMissing badPort)
  badDeadline <- loopbackClient 8080 0
  check "invalid deadline rejected" (isMissing badDeadline)
  completed <- timeout 90000000 runCases
  check "loopback suite deadline" (completed == Just ())
  where isMissing = maybe True (const False)

runCases :: IO ()
runCases = do
  forM_ [("text", [False]), ("batch", [False, True]), ("mixed", [False]), ("image", [False])] $
    \(name, flags) -> do
      input <- fixture name "request"
      reply <- fixture name "reply"
      response <- exchange name input (Just input) (send status200 [] reply)
        >>= either (fail . show) pure
      expected <- parse reply
      let rows = responseResults response
      check name (toJSON response == expected && map resultFlagged rows == flags)
      let scores = case name of
            "batch" -> [0.01, 0.93]
            "mixed" -> [0.03]
            "image" -> [0.05]
            _ -> [0.01]
          violence = map (`category` "violence") rows
      check "ordered violence scores and flags"
        (map categoryScore violence == scores && map categoryFlag violence == map Just flags)
      forM_ rows $ \row -> do
        check "both nullable flags" (all ((== Nothing) . categoryFlag)
          [category row "illicit", category row "illicit/violent"])
        let violenceCategory = category row "violence"
            harassment = category row "harassment"
            (violenceTypes, harassmentTypes) = case name of
              "image" -> (["image"], Unsupported)
              "mixed" -> (["text", "image"], AppliesTo (NE.fromList ["text"]))
              _ -> (["text"], AppliesTo (NE.fromList ["text"]))
        check "modalities" (categoryAppliedInputTypes violenceCategory == violenceTypes
          && categoryApplicability harassment == harassmentTypes)
  textReply <- fixture "text" "reply"
  textRequest <- fixture "text" "request"
  batchRequest <- fixture "batch" "request"
  invalid <- fixture "invalid" "request"
  truncated <- fixture "truncated" "reply"
  let omitted = "{\"input\":[{\"type\":\"image_url\",\"image_url\":{\"url\":\"data:image/png;base64,cHJpdmF0ZQ==\",\"future\":1},\"future_part\":2}],\"future_request\":3}"
  future <- parse textReply
  let withFuture = field "future_top" (const Null) $ onRow
        (field "future_row" (const Null)
        . field "categories" (field "future/category" (const (object [])))
        . field "category_applied_input_types" (field "violence" (const (toJSON ["text", "future" :: String]))))
        future
  result <- exchange "omitted model and future keys" omitted (Just omitted)
    (send status200 [] (encode withFuture)) >>= either (fail . show) pure
  check "future keys and modality retained" (toJSON result == withFuture
    && map (\row -> categoryAppliedInputTypes (category row "violence")) (responseResults result)
      == [["text", "future"]])
  failure "invalid input" invalid Nothing (send status200 [] textReply) InvalidRequest
  forM_ ["categories", "category_scores", "category_applied_input_types"] $ \key ->
    failure "missing map" omitted (Just omitted)
      (send status200 [] (encode (onRow (remove key) future))) InvalidReply
  failure "score outside unit interval" omitted (Just omitted)
    (send status200 [] (encode (onRow (field "category_scores"
      (field "violence" (const (Number 1.01)))) future))) InvalidReply
  let (prefix, token) = BS.breakSubstring "0.01" (BL.toStrict textReply)
  check "overflow replacement found" (not (BS.null token))
  failure "raw exponent overflow" omitted (Just omitted)
    (send status200 [] (BL.fromStrict (prefix <> "1e18446744073709551616" <> BS.drop 4 token))) InvalidReply
  failure "wrong cardinality" batchRequest (Just batchRequest)
    (send status200 [] textReply) InvalidReply
  failure "malformed error body" omitted (Just omitted)
    (send status400 [] "{\"error\":\"private-reply") (UnexpectedStatus 400)
  failure "rate limit" omitted (Just omitted)
    (send status429 [("Retry-After", "1")] "private-reply") RateLimited
  failure "redirect" omitted (Just omitted)
    (send status307 [(hLocation, "/redirect-target")] "private-reply") (UnexpectedStatus 307)
  failure "truncated success" omitted (Just omitted)
    (send status200 [] truncated) InvalidReply
  failure "oversized chunked response" omitted (Just omitted)
    (\_ respond -> respond (Wai.responseStream status200 [] (\write _ ->
      forM_ [1 .. 9 :: Int] (const (write (lazyByteString (BL.replicate (1024 * 1024) 32)))))))
    ReplyTooLarge
  stalled <- exchangeWithDeadline 6000000 "stalled peer" textRequest (Just textRequest)
    (\release respond -> readMVar release >> send status200 [] textReply release respond)
  check "stalled peer deadline" (stalled == Left DeadlineExceeded)

type Reply = MVar () -> (Wai.Response -> IO Wai.ResponseReceived) -> IO Wai.ResponseReceived

send :: Status -> ResponseHeaders -> BL.ByteString -> Reply
send status headers body _ respond = respond (Wai.responseLBS status headers body)

exchange :: String -> BL.ByteString -> Maybe BL.ByteString -> Reply
         -> IO (Either Failure Response)
exchange = exchangeWithDeadline 30000000

exchangeWithDeadline :: Int -> String -> BL.ByteString -> Maybe BL.ByteString -> Reply
                     -> IO (Either Failure Response)
exchangeWithDeadline deadline label input expected reply = do
  seen <- newIORef []
  release <- newEmptyMVar
  let peer request respond = do
        body <- Wai.strictRequestBody request
        atomicModifyIORef' seen $ \requests ->
          ((Wai.requestMethod request, Wai.rawPathInfo request <> Wai.rawQueryString request, Wai.requestHeaders request, body) : requests, ())
        reply release respond
  result <- testWithApplication (pure peer) $ \port -> do
    configured <- loopbackClient port deadline
    case configured of
      Nothing -> fail "Expected a valid loopback port"
      Just client -> submitJSON client input `finally` putMVar release ()
  requests <- readIORef seen
  case (expected, requests) of
    (Nothing, []) -> pure ()
    (Just body, [(verb, path, headers, actual)]) -> do
      expectedBody <- parse body
      actualBody <- parse actual
      check (label ++ " request body") (expectedBody == actualBody)
      check (label ++ " request metadata")
        (verb == methodPost && path == "/v1/moderations"
          && lookup hContentType headers == Just "application/json"
          && lookup hAuthorization headers == Nothing)
    _ -> fail (label ++ " unexpected request count " ++ show (length requests))
  putStrLn (label ++ " requests " ++ show (length requests))
  pure result

failure :: String -> BL.ByteString -> Maybe BL.ByteString -> Reply -> Failure -> IO ()
failure label input expected reply reason = do
  actual <- exchange label input expected reply
  -- Exact closed errors assert no result, input, image data, header or raw body escapes.
  check (label ++ " redacted failure") (either (== reason) (const False) actual)

fixture :: String -> String -> IO BL.ByteString
fixture name kind = BL.readFile ("test/fixtures/" ++ name ++ "-" ++ kind ++ ".json")

parse :: BL.ByteString -> IO Value
parse = either (const (fail "Expected fixture JSON")) pure . eitherDecode

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)

category :: Result -> Text -> Category
category row name = case filter ((== name) . categoryName) (resultCategories row) of
  [match] -> match
  _ -> error "Expected exactly one category"

field :: Key -> (Value -> Value) -> Value -> Value
field key f (Object fields) = Object (KM.insert key (f (maybe Null id (KM.lookup key fields))) fields)
field _ _ _ = error "Expected fixture object"

remove :: Key -> Value -> Value
remove key (Object fields) = Object (KM.delete key fields)
remove _ _ = error "Expected fixture object"

onRow :: (Value -> Value) -> Value -> Value
onRow change = field "results" $ \rows -> case fromJSON rows of
  Success [row] -> toJSON [change row]
  _ -> error "Expected a single fixture row"
