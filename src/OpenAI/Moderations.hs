{-# LANGUAGE OverloadedStrings #-}

-- | JSON bodies for ordinary text and image moderation.
module OpenAI.Moderations
  ( Request, mkRequest, requestInput, requestModel
  , Input (..), Part, textPart, imagePart, partText, partImageUrl
  , Response, responseId, responseModel, responseResults
  , Result, resultFlagged, resultCategories
  , Category (..), Applicability (..), categoryApplicability
  , decodeResponseFor, validateCardinality
  ) where

import Control.Monad (unless, when)
import Data.Aeson hiding (Result)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser)
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as Bytes
import Data.Char (digitToInt, isDigit)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Scientific (Scientific)
import Data.Text (Text)

data Request = Request Input (Maybe Text) Object deriving (Eq, Show)

data Input
  = SingleText Text
  | TextBatch (NonEmpty Text)
  | Multimodal (NonEmpty Part)
  deriving (Eq, Show)

-- Keep the tagged object intact for round trips, including nested image metadata.
data Part = TextPart Text Object | ImagePart Text Object deriving (Eq, Show)

textPart :: Text -> Part
textPart value = TextPart value (KM.fromList [("type", "text"), ("text", String value)])

imagePart :: Text -> Part
imagePart url = ImagePart url (KM.fromList
  [("type", "image_url"), ("image_url", object ["url" .= url])])

partText :: Part -> Maybe Text
partText (TextPart value _) = Just value
partText _ = Nothing

partImageUrl :: Part -> Maybe Text
partImageUrl (ImagePart url _) = Just url
partImageUrl _ = Nothing

mkRequest :: Input -> Maybe Text -> Either String Request
mkRequest input model
  | model == Just "omni-moderation-csam-latest" = Left "Restricted model is outside this protocol"
  | otherwise = Right (Request input model KM.empty)

requestInput :: Request -> Input
requestInput (Request input _ _) = input

requestModel :: Request -> Maybe Text
requestModel (Request _ model _) = model

instance FromJSON Part where
  parseJSON = withObject "moderation input part" $ \o -> do
    tag <- o .: "type"
    case tag :: Text of
      "text" -> TextPart <$> o .: "text" <*> pure o
      "image_url" -> do
        image <- o .: "image_url"
        ImagePart <$> image .: "url" <*> pure o
      _ -> fail "Unknown moderation input part type"

instance ToJSON Part where
  toJSON (TextPart _ o) = Object o
  toJSON (ImagePart _ o) = Object o

instance FromJSON Input where
  parseJSON (String value) = pure (SingleText value)
  parseJSON (Array items) = case NE.nonEmpty (toList items) of
    Nothing -> fail "Moderation input array must be nonempty"
    Just values -> case NE.head values of
      String _ -> TextBatch <$> traverse parseJSON values
      _ -> Multimodal <$> traverse parseJSON values
  parseJSON _ = fail "Expected moderation input string or array"

instance ToJSON Input where
  toJSON (SingleText value) = String value
  toJSON (TextBatch values) = toJSON values
  toJSON (Multimodal values) = toJSON values

instance FromJSON Request where
  parseJSON = withObject "moderation request" $ \o -> do
    input <- o .: "input"
    model <- traverse parseJSON (KM.lookup "model" o)
    case mkRequest input model of
      Left err -> fail err
      Right (Request i m _) -> pure (Request i m (KM.delete "model" (KM.delete "input" o)))

instance ToJSON Request where
  toJSON (Request input model extras) =
    Object (KM.insert "input" (toJSON input) (maybe extras insertModel model))
    where insertModel value = KM.insert "model" (String value) extras

data Response = Response Text Text [Result] Object deriving (Eq, Show)

data Result = Result Bool [Category] Object deriving (Eq, Show)

-- | A validated observation for a required category.
-- A flag of 'Nothing' represents explicit JSON null.
data Category = Category
  { categoryName :: Text
  , categoryFlag :: Maybe Bool
  , categoryScore :: Scientific
  , categoryAppliedInputTypes :: [Text]
  } deriving (Eq, Show)

data Applicability = Unsupported | AppliesTo (NonEmpty Text) deriving (Eq, Show)

-- | Empty applicability is unsupported, regardless of score or flag.
categoryApplicability :: Category -> Applicability
categoryApplicability = maybe Unsupported AppliesTo . NE.nonEmpty . categoryAppliedInputTypes

responseId :: Response -> Text
responseId (Response identifier _ _ _) = identifier

responseModel :: Response -> Text
responseModel (Response _ model _ _) = model

responseResults :: Response -> [Result]
responseResults (Response _ _ results _) = results

resultFlagged :: Result -> Bool
resultFlagged (Result flagged _ _) = flagged

-- | Required categories in alphabetical order. Future categories remain in the JSON.
resultCategories :: Result -> [Category]
resultCategories (Result _ categories _) = categories

instance FromJSON Response where
  parseJSON = withObject "moderation response" $ \o ->
    Response <$> o .: "id" <*> o .: "model" <*> o .: "results" <*> pure o

instance ToJSON Response where
  toJSON (Response _ _ _ o) = Object o

instance FromJSON Result where
  parseJSON = withObject "moderation result" $ \o -> do
    flagged <- o .: "flagged"
    flags <- o .: "categories"
    scores <- o .: "category_scores"
    applied <- o .: "category_applied_input_types"
    categories <- traverse (parseCategory flags scores applied) requiredCategories
    pure (Result flagged categories o)

instance ToJSON Result where
  toJSON (Result _ _ o) = Object o

requiredCategories :: [Key]
requiredCategories =
  [ "harassment", "harassment/threatening", "hate", "hate/threatening"
  , "illicit", "illicit/violent", "self-harm", "self-harm/instructions"
  , "self-harm/intent", "sexual", "sexual/minors", "violence", "violence/graphic"
  ]

parseCategory :: Object -> Object -> Object -> Key -> Parser Category
parseCategory flags scores applied key = do
  flagValue <- flags .: key
  flag <- case flagValue of
    Null | key == "illicit" || key == "illicit/violent" -> pure Nothing
    _ -> Just <$> parseJSON flagValue
  score <- scores .: key
  unless (score >= 0 && score <= 1) $
    fail ("Category score out of range: " ++ show key)
  types <- applied .: key
  when ("image" `elem` types && key `notElem` imageCategories) $
    fail ("Image applicability is invalid for category: " ++ show key)
  pure (Category (Key.toText key) flag score types)
  where
    imageCategories =
      ["self-harm", "self-harm/instructions", "self-harm/intent", "sexual", "violence", "violence/graphic"]

-- | Validate the ordered row count against the originating request.
validateCardinality :: Request -> Response -> Either String ()
validateCardinality request response
  | actual == expected = Right ()
  | otherwise = Left ("Expected " ++ show expected ++ " moderation results, got " ++ show actual)
  where
    actual = length (responseResults response)
    expected = case requestInput request of
      TextBatch values -> NE.length values
      _ -> 1

-- Aeson 2.2.5.1 accumulates exponents in Int. Check number tokens before
-- decoding, including the fractional digit adjustment to the exponent.
-- Aeson still validates the JSON syntax.
checkNumberExponents :: BL.ByteString -> Either String ()
checkNumberExponents = scan
  where
    scan bytes = case Bytes.uncons bytes of
      Nothing -> Right ()
      Just ('"', rest) -> skipString rest
      Just (c, _) | isDigit c -> number bytes
      Just (_, rest) -> scan rest

    skipString bytes = case Bytes.uncons (Bytes.dropWhile ordinary bytes) of
      Just ('\\', rest) -> skipString (Bytes.drop 1 rest)
      Just ('"', rest) -> scan rest
      _ -> Right ()
    ordinary c = c /= '"' && c /= '\\'

    number bytes =
      case Bytes.uncons (Bytes.dropWhile isDigit bytes) of
        Just ('.', rest) ->
          let (fraction, remaining) = Bytes.span isDigit rest
          in exponentPart (toInteger (Bytes.length fraction)) remaining
        _ -> exponentPart 0 (Bytes.dropWhile isDigit bytes)

    exponentPart fraction bytes = case Bytes.uncons bytes of
      Just (c, rest) | c == 'e' || c == 'E' -> case Bytes.uncons rest of
        Just ('-', digits) -> checkExponent negate fraction digits
        Just ('+', digits) -> checkExponent id fraction digits
        _ -> checkExponent id fraction rest
      _ -> scan bytes

    checkExponent sign fraction bytes = do
      let (digits, remaining) = Bytes.span isDigit bytes
          limit = toInteger (maxBound :: Int)
          -- Saturate to keep the accumulator bounded even for long tokens.
          magnitude = Bytes.foldl' (\acc c -> min (limit + 1)
            (10 * acc + toInteger (digitToInt c))) 0 digits
      when (magnitude > limit || sign magnitude - fraction < negate limit) $
        Left "JSON number exponent exceeds supported range"
      scan remaining

-- | Decode a complete response and check its result count before returning it.
-- Use this entry point for raw replies to check exponents before Aeson converts
-- numbers to 'Scientific'.
decodeResponseFor :: Request -> BL.ByteString -> Either String Response
decodeResponseFor request bytes = do
  checkNumberExponents bytes
  response <- eitherDecode bytes
  validateCardinality request response
  pure response
