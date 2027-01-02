{-# LANGUAGE OverloadedStrings #-}

-- | Opt-in HTTP transport for ordinary text and image moderation.
module OpenAI.Moderations.Client
  ( Client
  , Failure(..)
  , openAIClient
  , loopbackClient
  , submit
  , submitJSON
  ) where

import Control.Exception (evaluate, try)
import Data.Aeson (eitherDecode, encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types
import qualified OpenAI.Moderations as Moderations
import System.Timeout (timeout)

data Client = Client HTTP.Manager HTTP.Request Int

-- | Errors exclude request bodies, authorization and service response bodies.
data Failure
  = InvalidRequest
  | InvalidReply
  | ReplyTooLarge
  | TransportFailure
  | DeadlineExceeded
  | RateLimited
  | UnexpectedStatus Int
  deriving (Eq, Show)

-- | Use a TLS-enabled manager that verifies the service certificate.
-- Supply the token without the Bearer prefix. No environment is consulted.
openAIClient :: HTTP.Manager -> BS.ByteString -> Maybe Client
openAIClient manager token
  | BS.null token || BS.any (\byte -> byte < 33 || byte > 126) token = Nothing
  | otherwise = Just (makeClient manager True "api.openai.com" 443
      [(hAuthorization, "Bearer " <> token)] 15000000)

-- | Use direct, credential-free IPv4 loopback with a deadline in microseconds.
loopbackClient :: Int -> Int -> IO (Maybe Client)
loopbackClient port deadline
  | port > 0 && port <= 65535 && deadline > 0 = do
      let settings = HTTP.managerSetProxy HTTP.noProxy
            HTTP.defaultManagerSettings { HTTP.managerRetryableException = const False }
      manager <- HTTP.newManager settings
      pure (Just (makeClient manager False "127.0.0.1" port [] deadline))
  | otherwise = pure Nothing

makeClient :: HTTP.Manager -> Bool -> BS.ByteString -> Int -> RequestHeaders -> Int -> Client
makeClient manager tls hostname port headers deadline =
  Client manager HTTP.defaultRequest
    { HTTP.host = hostname
    , HTTP.port = port
    , HTTP.secure = tls
    , HTTP.method = methodPost
    , HTTP.path = "/v1/moderations"
    , HTTP.requestHeaders = (hContentType, "application/json") : headers
    , HTTP.redirectCount = 0
    , HTTP.responseTimeout = HTTP.responseTimeoutMicro deadline
    , HTTP.checkResponse = \_ _ -> pure ()
    } deadline

-- | Submit a typed request and decode the reply against its input cardinality.
submit :: Client -> Moderations.Request -> IO (Either Failure Moderations.Response)
submit (Client manager template deadline) request = do
  let outbound = template { HTTP.requestBody = HTTP.RequestBodyLBS (encode request) }
  result <- timeout deadline (try (HTTP.withResponse outbound manager readReply))
  pure $ case result of
    Nothing -> Left DeadlineExceeded
    Just (Left (HTTP.HttpExceptionRequest _ HTTP.ResponseTimeout)) -> Left DeadlineExceeded
    Just (Left (HTTP.HttpExceptionRequest _ HTTP.ConnectionTimeout)) -> Left DeadlineExceeded
    Just (Left _) -> Left TransportFailure
    Just (Right reply) -> reply
  where
    readReply response
      | HTTP.responseStatus response == status200 = do
          body <- readBounded (HTTP.responseBody response)
          evaluate (body >>= either (const (Left InvalidReply)) Right
            . Moderations.decodeResponseFor request)
      | HTTP.responseStatus response == status429 = pure (Left RateLimited)
      | otherwise = pure (Left (UnexpectedStatus (statusCode (HTTP.responseStatus response))))

-- | Decode input before opening a connection. Parsing errors contain no input.
submitJSON :: Client -> BL.ByteString -> IO (Either Failure Moderations.Response)
submitJSON client input = case eitherDecode input of
  Left _ -> pure (Left InvalidRequest)
  Right request -> submit client request

-- Count decompressed bytes, including for chunked replies without Content-Length.
readBounded :: HTTP.BodyReader -> IO (Either Failure BL.ByteString)
readBounded reader = go (8 * 1024 * 1024) []
  where
    go remaining chunks = do
      chunk <- HTTP.brRead reader
      if BS.null chunk
        then pure (Right (BL.fromChunks (reverse chunks)))
        else if BS.length chunk > remaining
          then pure (Left ReplyTooLarge)
          else go (remaining - BS.length chunk) (chunk : chunks)
