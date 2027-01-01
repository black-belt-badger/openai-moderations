{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (unless)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as Bytes
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import OpenAI.Moderations

main :: IO ()
main = do
  golden "text" [False] [["text"]] [AppliesTo ("text" :| [])]
  golden "batch" [False, True] [["text"], ["text"]] (replicate 2 (AppliesTo ("text" :| [])))
  golden "mixed" [False] [["text", "image"]] [AppliesTo ("text" :| [])]
  golden "image" [False] [["image"]] [Unsupported]
  request <- fixture "text" "request" >>= decoded . eitherDecode
  bytes <- fixture "text" "reply"
  let rawScore token = Bytes.pack (replaceScore (Bytes.unpack bytes))
        where
          replaceScore ('0':'.':'0':'1':rest) = token ++ rest
          replaceScore (c:rest) = c : replaceScore rest
          replaceScore [] = error "Expected violence score in fixture"
      overflow = "1e18446744073709551616"
  check "raw positive exponent overflow" (isLeft (decodeResponseFor request (rawScore overflow)))
  check "raw negative exponent overflow"
    (isLeft (decodeResponseFor request (rawScore "1e-18446744073709551616")))
  check "ordinary exponent is accepted"
    (either (const False) (const True) (decodeResponseFor request (rawScore "1E-2")))
  check "exponent-like text is ignored"
    (either (const False) (const True) (decodeResponseFor request
      ("{\"future\":\"escaped quote \\\" " <> Bytes.pack overflow <> "\"," <> BL.drop 1 bytes)))
  reply <- decoded (eitherDecode bytes)
  let row = firstRow reply
      keys = case row of
        Object o -> case KM.lookup "categories" o of
          Just (Object flags) -> KM.keys flags
          _ -> error "Expected flags"
        _ -> error "Expected row"
      withRow newRow = change "results" (const (toJSON [newRow])) reply
      mutate field f = withRow (change field f row)
      invalid label = check label . isLeft . decodeResponseFor request . encode
      future = change "future_top" (const (object ["version" .= (2 :: Int)]))
             $ withRow
             $ change "future_row" (const Null)
             $ change "categories" (change "future/category" (const (object [])))
             $ change "category_scores" (change "future/category" (const Null))
             $ change "category_applied_input_types"
                 (change "future/category" (const (toJSON ["future" :: String]))
                 . change "violence" (const (toJSON ["image", "future" :: String]))) row
  response <- decoded (decodeResponseFor request (encode future))
  check "future response fields structurally retained" (toJSON response == future)
  let futureCategories = concatMap resultCategories (responseResults response)
  check "future modality exposed in order"
    (map categoryAppliedInputTypes (filter ((== "violence") . categoryName) futureCategories)
      == [["image", "future"]])
  mapM_ (\field -> do
    invalid "missing required map" (withRow (remove field row))
    mapM_ (\key -> invalid ("missing " ++ show field ++ "." ++ show key)
      (mutate field (remove key))) keys
    ) ["categories", "category_scores", "category_applied_input_types"]
  mapM_ (\(field, bad) ->
    invalid ("malformed known data in " ++ show field)
      (change "future" (const Null) (mutate field (change "violence" (const bad)))))
    [ ("categories", Null), ("categories", Number 0), ("categories", String "false")
    , ("category_scores", Null), ("category_scores", String "1")
    , ("category_scores", Number (-0.01)), ("category_scores", Number 1.01)
    , ("category_applied_input_types", Null), ("category_applied_input_types", String "text")
    , ("category_applied_input_types", toJSON [False])
    ]
  invalid "image in text-only applicability"
    (mutate "category_applied_input_types" (change "harassment" (const (toJSON ["image" :: String]))))
  invalid "missing response id" (remove "id" reply)
  invalid "invalid response model" (change "model" (const Null) reply)
  invalid "null overall flag" (withRow (change "flagged" (const Null) row))
  invalid "no rows" (change "results" (const (toJSON ([] :: [Value]))) reply)
  invalid "extra row" (change "results" (const (toJSON [row, row])) reply)
  check "truncated reply" (isLeft (decodeResponseFor request (BL.init (BL.init bytes))))
  mapM_ (\score -> do
    let scored = mutate "category_scores" (change "violence" (const (Number score)))
    parsed <- decoded (decodeResponseFor request (encode scored))
    check "inclusive score boundary" (toJSON parsed == scored)
    let violence = filter ((== "violence") . categoryName)
          (concatMap resultCategories (responseResults parsed))
    check "flags are independent of score" (map categoryFlag violence == [Just False])
    ) [0, 1]
  mapM_ (\body -> check "malformed request" (isLeft (eitherDecode body :: Either String Request)))
    [ "{\"input\":[]}", "{\"input\":[\"a\",{\"type\":\"text\",\"text\":\"b\"}]}"
    , "{\"input\":[{\"type\":\"text\",\"text\":\"b\"},\"a\"]}"
    , "{\"input\":[{\"type\":\"image_url\",\"image_url\":\"url\"}]}"
    , "{\"input\":[{\"type\":\"image_url\",\"image_url\":{}}]}"
    , "{\"input\":[{\"type\":\"image_url\",\"image_url\":{\"url\":null}}]}"
    , "{\"input\":[{\"type\":\"audio\"}]}"
    , "{\"input\":\"a\",\"model\":null}"
    , "{\"input\":\"a\",\"model\":\"omni-moderation-csam-latest\"}"
    ]
  omitted <- decoded (mkRequest (SingleText "tea") Nothing)
  check "omitted model" (toJSON omitted == object ["input" .= String "tea"])
  parts <- decoded (mkRequest (Multimodal (textPart "A dot" :| [imagePart "opaque"]))
    (Just "omni-moderation-2024-09-26"))
  check "construct tagged input" (toJSON parts == object
    [ "model" .= String "omni-moderation-2024-09-26"
    , "input" .= [ object ["type" .= String "text", "text" .= String "A dot"]
                 , object ["type" .= String "image_url", "image_url" .= object ["url" .= String "opaque"]]
                 ]
    ])
  let extraRequest = "{\"input\":[{\"type\":\"image_url\",\"image_url\":{\"url\":\"opaque\",\"extra\":1},\"extra\":2}],\"extra\":3}"
  parsed <- decoded (eitherDecode extraRequest :: Either String Request)
  expected <- decoded (eitherDecode extraRequest)
  check "request extras at all levels" (requestModel parsed == Nothing && toJSON parsed == expected)
  putStrLn "Passed 4 golden pairs and malformed input, response, and round-trip regressions"

golden :: String -> [Bool] -> [[String]] -> [Applicability] -> IO ()
golden name flags violence harassment = do
  requestBytes <- fixture name "request"
  replyBytes <- fixture name "reply"
  request <- decoded (eitherDecode requestBytes)
  response <- decoded (decodeResponseFor request replyBytes)
  expectedRequest <- decoded (eitherDecode requestBytes)
  expectedReply <- decoded (eitherDecode replyBytes)
  let results = responseResults response
      selected category = map (filter ((== category) . categoryName) . resultCategories) results
  check name (toJSON request == expectedRequest && toJSON response == expectedReply)
  check "explicit model" (requestModel request == Just "omni-moderation-latest")
  check "ordered overall flags" (map resultFlagged results == flags)
  check "violence applicability"
    (map (map (toJSON . categoryAppliedInputTypes)) (selected "violence") == map (pure . toJSON) violence)
  check "harassment applicability" (map (map categoryApplicability) (selected "harassment") == map pure harassment)
  check "nullable flags" (all (all ((== Nothing) . categoryFlag)) (selected "illicit" ++ selected "illicit/violent"))

fixture :: String -> String -> IO BL.ByteString
fixture name kind = BL.readFile ("test/fixtures/" ++ name ++ "-" ++ kind ++ ".json")

decoded :: Either String a -> IO a
decoded = either fail pure

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)

firstRow :: Value -> Value
firstRow (Object o) = case fromJSON (maybe Null id (KM.lookup "results" o)) of
  Success (row : _) -> row
  _ -> error "Expected fixture rows"
firstRow _ = error "Expected response object"

change :: Key -> (Value -> Value) -> Value -> Value
change key f (Object o) = Object (KM.insert key (f (maybe Null id (KM.lookup key o))) o)
change _ _ _ = error "Expected object"

remove :: Key -> Value -> Value
remove key (Object o) = Object (KM.delete key o)
remove _ _ = error "Expected object"
