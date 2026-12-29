{-# LANGUAGE GADTs, GeneralizedNewtypeDeriving, OverloadedStrings #-}
-- | Pure Batch operations. The result index is the successful HTTP reply type.
module OpenAI.Batch where

import Control.Monad (unless)
import Data.Aeson
import Data.Aeson.Types (Parser)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

newtype BatchId = BatchId Text deriving (Eq, Ord, Show, FromJSON, ToJSON)
newtype FileId = FileId Text deriving (Eq, Ord, Show, FromJSON, ToJSON)

data Operation a where
  Create :: CreateBatch -> Operation Batch
  Retrieve :: BatchId -> Operation Batch
  List :: ListOptions -> Operation BatchPage
  Cancel :: BatchId -> Operation Batch

-- | Path segments are unescaped. The client must escape each segment separately.
data Method = GET | POST deriving (Eq, Show)
data RequestParts = RequestParts Method [Text] [(Text, Text)] (Maybe Value)
  deriving (Eq, Show)

requestParts :: Operation a -> Either String RequestParts
requestParts (Create body) = RequestParts POST ["batches"] [] . Just <$> encodeCreate body
requestParts (Retrieve (BatchId bid)) = Right (RequestParts GET ["batches", bid] [] Nothing)
requestParts (Cancel (BatchId bid)) = Right (RequestParts POST ["batches", bid, "cancel"] [] Nothing)
requestParts (List (ListOptions cursor pageSize))
  | maybe False (\n -> n < 1 || n > 100) pageSize = Left "limit outside 1..100"
  | otherwise = Right (RequestParts GET ["batches"] query Nothing)
  where
    query = [("after", bid) | Just (BatchId bid) <- [cursor]]
         ++ [("limit", T.pack (show n)) | Just n <- [pageSize]]

data ListOptions = ListOptions { after :: Maybe BatchId, limit :: Maybe Int }
  deriving (Eq, Show)

data CreateBatch = CreateBatch
  { inputFile :: FileId, metadata :: Maybe (Map Text Text), outputExpiry :: Maybe Integer }
  deriving (Eq, Show)

-- | Seconds from file creation. Validate before handing bytes to a transport.
encodeCreate :: CreateBatch -> Either String Value
encodeCreate (CreateBatch file tags expiry)
  | maybe False (\s -> s < 3600 || s > 2592000) expiry = Left "output expiry outside 3600..2592000"
  | Just m <- tags, Map.size m > 16 || any ((> 64) . T.length) (Map.keys m)
                    || any ((> 512) . T.length) (Map.elems m) = Left "metadata exceeds Batch limits"
  | otherwise = Right $ object $
      ["endpoint" .= String "/v1/responses", "completion_window" .= String "24h", "input_file_id" .= file]
      ++ maybe [] (\v -> ["metadata" .= v]) tags
      ++ maybe [] (\v -> ["output_expires_after" .= object ["anchor" .= String "created_at", "seconds" .= v]]) expiry

data Status = Validating | Failed | InProgress | Finalizing | Completed | Expired
            | Cancelling | Cancelled | UnknownStatus Text deriving (Eq, Show)

instance FromJSON Status where
  parseJSON = withText "Batch status" $ \t -> pure $ case t of
    "validating" -> Validating
    "failed" -> Failed
    "in_progress" -> InProgress
    "finalizing" -> Finalizing
    "completed" -> Completed
    "expired" -> Expired
    "cancelling" -> Cancelling
    "cancelled" -> Cancelled
    _ -> UnknownStatus t

data Counts = Counts { total, completed, failed :: Integer } deriving (Eq, Show)
instance FromJSON Counts where
  parseJSON = withObject "Batch request counts" $ \o ->
    Counts <$> o .: "total" <*> o .: "completed" <*> o .: "failed"

data JobError = JobError
  { code, message, param :: Maybe Text, line :: Maybe Integer } deriving (Eq, Show)
instance FromJSON JobError where
  parseJSON = withObject "Batch validation error" $ \o ->
    JobError <$> o .:? "code" <*> o .:? "message" <*> o .:? "param" <*> o .:? "line"

data Usage = Usage
  { inputTokens, cachedTokens, outputTokens, reasoningTokens, totalTokens :: Integer } deriving (Eq, Show)
instance FromJSON Usage where
  parseJSON = withObject "Batch usage" $ \o ->
    Usage <$> o .: "input_tokens" <*> (o .: "input_tokens_details" >>= (.: "cached_tokens"))
          <*> o .: "output_tokens" <*> (o .: "output_tokens_details" >>= (.: "reasoning_tokens"))
          <*> o .: "total_tokens"

data Batch = Batch
  { batchId :: BatchId, endpoint :: Text, inputFileId :: FileId, completionWindow :: Text
  , status :: Status, createdAt :: Integer, model :: Maybe Text
  , outputFileId, errorFileId :: Maybe FileId, counts :: Maybe Counts
  , errors :: Maybe [JobError], usage :: Maybe Usage, jobMetadata :: Maybe (Map Text Text)
  , inProgressAt, expiresAt, finalizingAt, completedAt, failedAt, expiredAt,
    cancellingAt, cancelledAt :: Maybe Integer
  } deriving (Eq, Show)

objectKind :: Text -> Object -> Parser ()
objectKind expected o = do
  actual <- o .: "object"
  unless (actual == expected) (fail "unexpected object discriminator")

instance FromJSON Batch where
  parseJSON = withObject "Batch" $ \o -> do
    objectKind "batch" o
    let errorList x = x .:? "data" .!= []
    Batch <$> o .: "id" <*> o .: "endpoint" <*> o .: "input_file_id" <*> o .: "completion_window"
          <*> o .: "status" <*> o .: "created_at" <*> o .:? "model" <*> o .:? "output_file_id"
          <*> o .:? "error_file_id" <*> o .:? "request_counts" <*> (o .:? "errors" >>= traverse errorList)
          <*> o .:? "usage" <*> o .:? "metadata" <*> o .:? "in_progress_at" <*> o .:? "expires_at"
          <*> o .:? "finalizing_at" <*> o .:? "completed_at" <*> o .:? "failed_at" <*> o .:? "expired_at"
          <*> o .:? "cancelling_at" <*> o .:? "cancelled_at"

data BatchPage = BatchPage
  { jobs :: [Batch], firstId, lastId :: Maybe BatchId, hasMore :: Bool } deriving (Eq, Show)
instance FromJSON BatchPage where
  parseJSON = withObject "Batch list" $ \o -> do
    objectKind "list" o
    BatchPage <$> o .: "data" <*> o .:? "first_id" <*> o .:? "last_id" <*> o .: "has_more"
