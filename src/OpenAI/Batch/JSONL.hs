{-# LANGUAGE GeneralizedNewtypeDeriving, OverloadedStrings #-}
module OpenAI.Batch.JSONL
  ( CustomId(..), InputRow(..), RowError(..), ResultRow(..), Result(..)
  , encodeInputs, decodeInputs, decodeResults, Reconciliation(..), reconcile
  ) where

import Control.Monad (unless, when)
import Data.Aeson hiding (Result, Success)
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy as L
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified OpenAI.Responses as R

newtype CustomId = CustomId Text deriving (Eq, Ord, Show, FromJSON, ToJSON)
data InputRow = InputRow CustomId R.CreateResponse deriving (Eq, Show)

instance FromJSON InputRow where
  parseJSON = withObject "Batch Responses input" $ \o -> do
    method <- o .: "method"
    url <- o .: "url"
    unless (method == String "POST" && url == String "/v1/responses") (fail "expected POST /v1/responses")
    InputRow <$> o .: "custom_id" <*> o .: "body"

data RowError = RowError { errorLine :: Int, problem :: String } deriving (Eq, Show)

validateInputs :: (a -> Either String InputRow) -> [a] -> Either RowError ()
validateInputs _ [] = Left (RowError 1 "empty batch")
validateInputs readRow rows = go 1 S.empty Nothing rows
  where
    go _ _ _ [] = Right ()
    go n seen previousModel (row : rest) = do
      let reject = Left . RowError n
      when (n > 50000) (reject "batch exceeds 50000 requests")
      InputRow key req <- either reject Right (readRow row)
      when (S.member key seen) (reject "duplicate custom_id")
      when (R.createResponseStream req == R.Present (Just True)) (reject "stream=true")
      case R.createResponseModel req of
        R.Present m | maybe True (== m) previousModel -> go (n+1) (S.insert key seen) (Just m) rest
                    | otherwise -> reject "mixed models"
        _ -> reject "missing model"

-- | UTF-8 bytes with one LF-terminated JSON object per request.
encodeInputs :: [InputRow] -> Either RowError BS.ByteString
encodeInputs rows = do
  let wireRow (InputRow key req) = object
        ["custom_id" .= key, "method" .= String "POST", "url" .= String "/v1/responses", "body" .= req]
      wireRows = map wireRow rows
  validateInputs (parseEither parseJSON) wireRows
  let bytes = B.unlines (map (L.toStrict . encode) wireRows)
  checkSize bytes
  pure bytes

checkSize :: BS.ByteString -> Either RowError ()
checkSize bytes = when (BS.length bytes > 200000000) (Left (RowError 0 "input exceeds 200 MB"))

decodeLines :: FromJSON a => BS.ByteString -> Either RowError [a]
decodeLines = traverse parse . zip [1..] . B.lines
  where parse (n, bytes) = either (Left . RowError n) Right (eitherDecodeStrict' bytes)

decodeInputs :: BS.ByteString -> Either RowError [InputRow]
decodeInputs bytes = do
  checkSize bytes
  rows <- decodeLines bytes
  validateInputs Right rows
  pure rows

data Result = Success Int Text R.Response | HttpFailure Int Text Value | RequestFailure Text Text
  deriving (Eq, Show)
data ResultRow = ResultRow { rowId :: Text, customId :: CustomId, result :: Result } deriving (Eq, Show)

instance FromJSON ResultRow where
  parseJSON = withObject "Batch result" $ \o -> do
    response <- o .: "response"
    err <- o .: "error"
    outcome <- case (response, err) of
      (Just r, Nothing) -> do
        status <- r .: "status_code"
        requestId <- r .: "request_id"
        if status >= 200 && status < 300
          then Success status requestId <$> r .: "body"
          else HttpFailure status requestId <$> r .: "body"
      (Nothing, Just e) -> RequestFailure <$> e .: "code" <*> e .: "message"
      _ -> fail "expected exactly one non-null response or error"
    ResultRow <$> o .: "id" <*> o .: "custom_id" <*> pure outcome

decodeResults :: BS.ByteString -> Either RowError [ResultRow]
decodeResults = decodeLines

-- | Combine decoded output and error rows. Ambiguous IDs never choose a winner.
data Reconciliation = Reconciliation
  { matched :: M.Map CustomId ResultRow, missing :: S.Set CustomId
  , unexpected :: S.Set CustomId, duplicates :: S.Set CustomId } deriving (Eq, Show)

reconcile :: S.Set CustomId -> [ResultRow] -> Reconciliation
reconcile expected rows = Reconciliation unique (expected S.\\ seen) (seen S.\\ expected) repeated
  where
    (byId, repeated) = foldl' insert (M.empty, S.empty) rows
    insert (m, d) row = let k = customId row in
      (M.insert k row m, if M.member k m then S.insert k d else d)
    seen = M.keysSet byId
    unique = M.restrictKeys byId (expected S.\\ repeated)
