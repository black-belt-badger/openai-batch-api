{-# LANGUAGE OverloadedStrings #-}
import Data.Aeson hiding (Result, Success)
import qualified Data.ByteString.Char8 as B
import Data.Either (isLeft)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import OpenAI.Batch
import OpenAI.Batch.JSONL
import qualified OpenAI.Responses as R
import Test.Hspec

-- Public usage: each operation fixes its declared successful reply type.
jobCalls :: (Operation Batch, Operation Batch, Operation BatchPage, Operation Batch)
jobCalls = (Create create, Retrieve bid, List (ListOptions Nothing Nothing), Cancel bid)
  where bid = BatchId "b0"

create :: CreateBatch
create = CreateBatch (FileId "file-input") Nothing Nothing

main :: IO ()
main = hspec $ do
  it "constructs four typed operations and the Responses-only create payload" $ do
    let (submit, retrieve, list, cancel) = jobCalls
    requestParts submit `shouldBe` (RequestParts POST ["batches"] [] . Just <$> encodeCreate create)
    requestParts retrieve `shouldBe` Right (RequestParts GET ["batches","b0"] [] Nothing)
    requestParts cancel `shouldBe` Right (RequestParts POST ["batches","b0","cancel"] [] Nothing)
    requestParts list `shouldBe` Right (RequestParts GET ["batches"] [] Nothing)
    requestParts (List (ListOptions (Just (BatchId "b0")) (Just 100))) `shouldBe`
      Right (RequestParts GET ["batches"] [("after","b0"),("limit","100")] Nothing)
    requestParts (List (ListOptions Nothing (Just 0))) `shouldSatisfy` isLeft
    encodeCreate create `shouldBe` Right (object ["input_file_id" .= String "file-input",
      "endpoint" .= String "/v1/responses","completion_window" .= String "24h"])
    encodeCreate create{outputExpiry=Just 1} `shouldSatisfy` isLeft
  it "reads independent lifecycle snapshots and preserves unfamiliar wire values" $ do
    bytes <- B.readFile "test/fixtures/jobs.json"
    page <- either fail pure (eitherDecodeStrict' bytes)
    let js = jobs page
    map status js `shouldBe` [Validating,InProgress,Cancelling,Cancelled,Failed,Expired,Finalizing,Completed,UnknownStatus "future_status"]
    (firstId page,lastId page,hasMore page) `shouldBe` (Just (BatchId "b0"),Just (BatchId "b8"),False)
    (counts (js !! 1), cancellingAt (js !! 2)) `shouldBe` (Just (Counts 2 1 0),Just 1700000200)
    (outputFileId (js !! 3),errorFileId (js !! 3),errorFileId (js !! 0)) `shouldBe` (Just (FileId "file-partial"),Nothing,Nothing)
    errors (js !! 4) `shouldBe` Just [JobError (Just "invalid_json") Nothing Nothing (Just 2)]
    usage (js !! 7) `shouldBe` Just (Usage 12 3 4 2 16)
    endpoint (js !! 8) `shouldBe` "/v1/future"
  it "writes two separately framed records matching independent JSON and reads CRLF" $ do
    fixture <- B.readFile "test/fixtures/inputs.jsonl"
    let rows = [InputRow (CustomId "blue") (R.textCreate "fixture" "blue?"),
                InputRow (CustomId "green") (R.textCreate "fixture" "green?")]
    bytes <- either (fail . show) pure (encodeInputs rows)
    map (eitherDecodeStrict' :: B.ByteString -> Either String Value) (B.lines bytes)
      `shouldBe` map eitherDecodeStrict' (B.lines fixture)
    B.last bytes `shouldBe` '\n'
    decodeInputs (B.intercalate "\r\n" (B.lines fixture)) `shouldBe` Right rows
  it "rejects max_output_tokens of 1 in the second outgoing Responses body" $ do
    let request = R.textCreate "fixture" "x"
        rows limitValue =
          [ InputRow (CustomId "one") request
          , InputRow (CustomId "two") request{R.createResponseMaxOutputTokens=R.Present (Just limitValue)}
          ]
    case encodeInputs (rows 1) of
      Left (RowError n reason) -> do
        n `shouldBe` 2
        reason `shouldSatisfy` isInfixOf "max_output_tokens"
      Right _ -> expectationFailure "writer accepted max_output_tokens=1"
    (encodeInputs (rows 16) >>= decodeInputs) `shouldBe` Right (rows 16)
  it "rejects malformed, duplicate, streaming, mixed-model and misrouted inputs" $ do
    fixture <- B.readFile "test/fixtures/inputs.jsonl"
    let first = B.takeWhile (/= '\n') fixture
        row = InputRow (CustomId "other")
        req = R.textCreate "fixture" "x"
    fmap errorLine (either Just (const Nothing) (decodeInputs (B.unlines [first,"{"]))) `shouldBe` Just 2
    decodeInputs (B.unlines [first,first]) `shouldBe` Left (RowError 2 "duplicate custom_id")
    encodeInputs [row req{R.createResponseStream=R.Present (Just True)}] `shouldSatisfy` isLeft
    encodeInputs [row req, InputRow (CustomId "two") (R.textCreate "different" "y")] `shouldSatisfy` isLeft
    decodeInputs "{\"custom_id\":\"a\",\"method\":\"POST\",\"url\":\"/v1/other\",\"body\":{}}" `shouldSatisfy` isLeft
  it "joins shuffled success and failure records and detects ambiguous, missing and unknown IDs" $ do
    bytes <- B.readFile "test/fixtures/results.jsonl"
    rows <- either (fail . show) pure (decodeResults bytes)
    case map result rows of
      [Success 200 "req2" _, RequestFailure "batch_expired" "window expired"] -> pure ()
      other -> expectationFailure (show other)
    let key = CustomId
        expected = S.fromList (map key ["blue","green"])
    M.keysSet (matched (reconcile expected rows)) `shouldBe` expected
    let report = reconcile (S.map key (S.fromList ["green","absent"])) (rows ++ take 1 rows)
    (duplicates report,missing report,unexpected report,matched report)
      `shouldBe` (S.singleton (key "green"),S.singleton (key "absent"),S.singleton (key "blue"),M.empty)
  it "preserves a non-2xx inner body and rejects invalid envelopes and typed success bodies" $ do
    let frame response err = B.concat ["{\"id\":\"r\",\"custom_id\":\"a\",\"response\":",response,",\"error\":",err,"}"]
        http statusCode = B.concat ["{\"request_id\":\"q\",\"status_code\":",statusCode,",\"body\":{}}"]
    fmap (map result) (decodeResults (frame (http "400") "null")) `shouldBe` Right [HttpFailure 400 "q" (object [])]
    mapM_ (\b -> decodeResults b `shouldSatisfy` isLeft)
      [frame "null" "null",frame (http "400") "{}",frame (http "200") "null","{}\n{"]
  it "rejects a completed Batch row with a Responses incomplete reason" $ do
    fixture <- B.readFile "test/fixtures/results.jsonl"
    let completedRow = B.takeWhile (/= '\n') fixture
        (prefix, field) = B.breakSubstring "\"incomplete_details\":null" completedRow
        inconsistent = prefix <> "\"incomplete_details\":{\"reason\":\"max_output_tokens\"}"
          <> B.drop (B.length "\"incomplete_details\":null") field
    case decodeResults (B.unlines [completedRow, inconsistent]) of
      Left (RowError rowNumber reason) -> do
        rowNumber `shouldBe` 2
        reason `shouldSatisfy` isInfixOf "incomplete"
      Right rows -> expectationFailure ("accepted an inconsistent Responses outcome: " ++ show rows)
