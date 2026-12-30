module Expenses.Server.EventLogSpec where

import Config qualified
import CustomPrelude
import Data.Aeson (Value, eitherDecode, object, (.=))
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.Time (UTCTime (..), fromGregorian)
import Expenses.Server.EventLog
import Test.Syd (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "encoding" do
  it "encodes an `AddSuggestion` event" do
    let
      action =
        Action
          { username = Config.cronUser
          , ts = UTCTime (fromGregorian 2026 11 2) 0
          , transactionId = "tx1"
          , transactionDesc = "COMPRA AMAZON"
          , itemIndex = 0
          , actionType =
              AddSuggestion
                MkAddedSuggestion
                  { suggestion = "Item A\nItem B"
                  , emailAccount = "someone@gmail.com"
                  , emailId = "someone@gmail.com/m1"
                  , emailFrom = "Amazon.es <confirmar-envio@amazon.es>"
                  , emailSubject = "Chega amanhã"
                  , emailDate = "Tue, 28 Oct 2026 18:12:04 +0000"
                  }
          }
    eitherDecode @Value (encodingToLazyByteString (encoding action))
      `shouldBe` Right
        ( object
            [ "ts" .= ("2026-11-02T00:00:00Z" :: Text)
            , "user" .= ("cron" :: Text)
            , "type" .= ("AddSuggestion" :: Text)
            , "desc" .= ("COMPRA AMAZON" :: Text)
            , "tx" .= ("tx1" :: Text)
            , "idx" .= (0 :: Int)
            , "suggestion" .= ("Item A\nItem B" :: Text)
            , "emailAccount" .= ("someone@gmail.com" :: Text)
            , "emailId" .= ("someone@gmail.com/m1" :: Text)
            , "emailFrom" .= ("Amazon.es <confirmar-envio@amazon.es>" :: Text)
            , "emailSubject" .= ("Chega amanhã" :: Text)
            , "emailDate" .= ("Tue, 28 Oct 2026 18:12:04 +0000" :: Text)
            ]
        )
