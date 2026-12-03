{-# LANGUAGE OverloadedStrings #-}

module Hach.ChatGPTResponsesSpec (spec) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', newIORef)
import qualified Data.Text as T
import Hach.ChatGPT.Responses
  ( ResponsesResult, encodeResponsesRequest, readResponsesStream, responsesHttpError )
import Hach.Types
  ( AssistantResponse(..), EffortLevel(..), Message(..), TokenUsage(..)
  , ToolCall(..), ToolDef(..)
  )
import Test.Hspec

spec :: Spec
spec = describe "ChatGPT plan Responses transport" $ do
  it "sends developer guidance, a namespaced Hach tool, and a correlated result" $ do
    let parameters = Aeson.object ["type" Aeson..= ("object" :: T.Text)]
        request = encodeResponsesRequest "gpt-example"
          [ SystemMsg "Work locally"
          , GoalGuidanceMsg "Keep checking"
          , GoalNoticeMsg "Check the goal"
          , UserMsg "Read the notes"
          , AssistantMsg (Just "I will check.") [ToolCall "call_42" "read_file" "{}"]
          , ToolMsg "call_42" "read_file" "contents"
          ]
          [ToolDef "read_file" "Read a file" parameters]
          (Just "required") (Just EffortHigh)
    Just request `shouldBe` Aeson.decode (mconcat
      [ "{\"model\":\"gpt-example\",\"store\":false,\"stream\":true,"
      , "\"input\":[{\"role\":\"developer\",\"content\":\"Work locally\"},"
      , "{\"role\":\"user\",\"content\":\"Keep checking\"},"
      , "{\"role\":\"user\",\"content\":\"Check the goal\\n\\nRead the notes\"},"
      , "{\"role\":\"assistant\",\"content\":\"I will check.\"},"
      , "{\"type\":\"function_call\",\"namespace\":\"hach\",\"name\":\"read_file\","
      , "\"call_id\":\"call_42\",\"arguments\":\"{}\"},"
      , "{\"type\":\"function_call_output\",\"call_id\":\"call_42\",\"output\":\"contents\"}],"
      , "\"include\":[\"reasoning.encrypted_content\"],"
      , "\"tools\":[{\"type\":\"namespace\",\"name\":\"hach\","
      , "\"description\":\"Tools executed by Hach.\",\"tools\":[{\"type\":\"function\","
      , "\"name\":\"read_file\",\"description\":\"Read a file\","
      , "\"parameters\":{\"type\":\"object\"},\"strict\":false}]}],"
      , "\"tool_choice\":\"required\",\"reasoning\":{\"effort\":\"high\"}}"
      ])

  it "omits tool settings and unsupported request fields for text-only goal checks" $
    Just (encodeResponsesRequest "gpt-example" [UserMsg "Check the goal"] [] (Just "auto") Nothing)
      `shouldBe` Aeson.decode (mconcat
        [ "{\"model\":\"gpt-example\",\"input\":[{\"role\":\"user\","
        , "\"content\":\"Check the goal\"}],\"store\":false,\"stream\":true}"
        ])

  it "uses the completed output's text and call_id across split SSE chunks" $ do
    let stream = BS.concat
          [ ": ping\r\n\r\n"
          , "data: {\"type\":\"response.output_text.delta\",\"delta\":\"I will \"}\r\n\r\n"
          , "event: response.completed\r\n"
          , "data: {\"type\":\"response.completed\",\r\n"
          , "data: \"response\":{\"status\":\"completed\",\"output\":["
          , "{\"type\":\"message\",\"role\":\"assistant\",\"content\":["
          , "{\"type\":\"output_text\",\"text\":\"I will check.\"}]},"
          , "{\"type\":\"function_call\",\"status\":\"completed\",\"id\":\"fc_item\","
          , "\"call_id\":\"call_42\",\"namespace\":\"hach\","
          , "\"name\":\"mcp__notes__read\",\"arguments\":\"{}\"}],"
          , "\"usage\":{\"input_tokens\":7,\"output_tokens\":3,\"total_tokens\":10,"
          , "\"input_tokens_details\":{\"cached_tokens\":2}}}}\r\n\r\n"
          ]
    reply <- fixture (chunksOf 7 stream)
    reply `shouldBe` Right (AssistantResponse (Just "I will check.")
      [ToolCall "call_42" "mcp__notes__read" "{}"] (Just (TokenUsage 7 3 10 2 Nothing)))

  it "reports plan quota from an SSE failure after streaming has started" $ do
    reply <- fixture
      [ "data: {\"type\":\"response.in_progress\"}\n\n"
      , BS.concat
          [ "data: {\"type\":\"response.failed\",\"response\":{\"error\":"
          , "{\"code\":\"subscription_sharing_usage_limit_exceeded\",\"message\":\"raw provider details\"}}}\n\n"
          ]
      ]
    expectFailureContaining "sharing quota" reply
    expectFailureExcluding "raw provider details" reply

  it "retains usage when an incomplete reply cannot be used" $ do
    reply <- fixture
      [ BS.concat
          [ "data: {\"type\":\"response.incomplete\",\"response\":"
          , "{\"incomplete_details\":{\"reason\":\"max_output_tokens\"},"
          , "\"usage\":{\"input_tokens\":7,\"output_tokens\":3,\"total_tokens\":10}}}\n\n"
          ]
      ]
    reply `shouldBe` Left ("ChatGPT stopped at its output token limit.",
      Just (TokenUsage 7 3 10 0 Nothing))

  it "requires response.completed even after receiving an output item" $ do
    reply <- fixture
      [ "data: {\"type\":\"response.output_item.done\",\"item\":{\"type\":\"message\"}}\n\n"
      , "data: [DONE]\n\n"
      ]
    expectFailureContaining "ended before completion" reply

  it "reports HTTP quota separately from an ordinary rate limit" $ do
    let quota = responsesHttpError 429
          "{\"error\":{\"code\":\"subscription_sharing_usage_limit_exceeded\",\"message\":\"raw provider details\"}}"
    quota `shouldSatisfy` T.isInfixOf "sharing quota"
    quota `shouldSatisfy` (not . T.isInfixOf "raw provider details")
    responsesHttpError 429 "{}" `shouldSatisfy` T.isInfixOf "rate limited"

fixture :: [BS.ByteString] -> IO ResponsesResult
fixture parts = do
  chunks <- newIORef parts
  readResponsesStream $ atomicModifyIORef' chunks $ \remaining -> case remaining of
    [] -> ([], BS.empty)
    part : rest -> (rest, part)

chunksOf :: Int -> BS.ByteString -> [BS.ByteString]
chunksOf size bytes
  | BS.null bytes = []
  | otherwise = chunk : chunksOf size rest
  where
    (chunk, rest) = BS.splitAt size bytes

expectFailureContaining :: T.Text -> ResponsesResult -> Expectation
expectFailureContaining text result = case result of
  Left (actual, _) -> actual `shouldSatisfy` T.isInfixOf text
  Right reply -> expectationFailure ("Expected a transport failure, got " <> show reply)

expectFailureExcluding :: T.Text -> ResponsesResult -> Expectation
expectFailureExcluding text result = case result of
  Left (actual, _) -> actual `shouldSatisfy` (not . T.isInfixOf text)
  Right reply -> expectationFailure ("Expected a transport failure, got " <> show reply)
