{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Adapter (Failure(..), submit) where

import Control.Exception (try)
import Data.Aeson (eitherDecode, encode)
import qualified Data.ByteString.Lazy as BL
import Network.HTTP.Client
import Network.HTTP.Types
import qualified OpenAI.Moderations as Moderations
import System.Timeout (timeout)

data Failure
  = InvalidRequest
  | InvalidReply
  | TransportFailure
  | DeadlineExceeded
  | RateLimited
  | UnexpectedStatus Int
  deriving (Eq, Show)

submit :: Manager -> Int -> BL.ByteString -> IO (Either Failure Moderations.Response)
submit manager peerPort input = case eitherDecode input of
  Left _ -> pure (Left InvalidRequest)
  Right request -> do
    result <- timeout 2000000 (try (httpLbs (outbound request) manager))
    pure $ case result of
      Nothing -> Left DeadlineExceeded
      Just (Left (HttpExceptionRequest _ ResponseTimeout)) -> Left DeadlineExceeded
      Just (Left (_ :: HttpException)) -> Left TransportFailure
      Just (Right reply)
        | responseStatus reply == status200 ->
            either (const (Left InvalidReply)) Right
              (Moderations.decodeResponseFor request (responseBody reply))
        | responseStatus reply == status429 -> Left RateLimited
        | otherwise -> Left (UnexpectedStatus (statusCode (responseStatus reply)))
  where
    outbound request = defaultRequest
      { host = "127.0.0.1"
      , port = peerPort
      , method = methodPost
      , path = "/v1/moderations"
      , requestHeaders = [(hContentType, "application/json"), ("X-Moderation-Test", "synthetic-only")]
      , requestBody = RequestBodyLBS (encode request)
      , proxy = Nothing
      , redirectCount = 0
      , responseTimeout = responseTimeoutMicro 500000
      , checkResponse = \_ _ -> pure ()
      }
