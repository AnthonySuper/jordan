{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Main (main) where

import qualified Data.ByteString.Lazy as LBS
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import GHC.Generics (Generic)
import Jordan (FromJSON, ToJSON, parseFast, toJSONViaBuilder)
import Jordan.Servant
import Jordan.Servant.Server ()
import Network.HTTP.Types (hContentType, methodPost)
import Network.Wai (Request (..))
import Network.Wai.Test (SRequest (..), SResponse (..), defaultRequest, runSession, setPath, srequest)
import Servant.API
import Servant.Server (Application, Server, serve)
import Test.Hspec
#if MIN_VERSION_servant(0,20,2)
import Servant.API.QueryString (DeepQuery)
#endif
#if MIN_VERSION_servant(0,20,3)
import qualified Generics.SOP as GSOP
import Servant.API.MultiVerb (AsUnion, GenericAsUnion (..), MultiVerb, Respond)
#endif

data Widget = Widget {widgetName :: Text, widgetQty :: Int}
  deriving (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

#if MIN_VERSION_servant(0,20,3)
type WidgetMultiResponses =
  '[ Respond 200 "ok" (ViaJordan Widget),
     Respond 404 "not found" (ViaJordan Text)
   ]

data WidgetLookup
  = WidgetOk Widget
  | WidgetMissing Text
  deriving (Show, Eq, Generic)
  deriving (AsUnion WidgetMultiResponses) via (GenericAsUnion WidgetMultiResponses WidgetLookup)

instance GSOP.Generic WidgetLookup
#endif

type TestAPI =
  "echo" :> ReportingRequestBody Widget :> Post '[PlainJordanJSON] Widget
    :<|> "query-opt" :> OptionalJordanQuery "w" Widget :> Get '[JSON] (ViaJordan (Maybe Widget))
    :<|> "query-req" :> RequiredJordanQuery "w" Widget :> Get '[JSON] (ViaJordan Widget)
#if MIN_VERSION_servant(0,20,2)
    :<|> "deep" :> DeepQuery "w" (ViaJordan Widget) :> Get '[JSON] (ViaJordan Widget)
#endif
#if MIN_VERSION_servant(0,20,3)
    :<|> "multi" :> Capture "name" Text :> MultiVerb 'GET '[JSON] WidgetMultiResponses WidgetLookup
#endif

testServer :: Server TestAPI
testServer =
  pure
    :<|> (pure . ViaJordan)
    :<|> (pure . ViaJordan)
#if MIN_VERSION_servant(0,20,2)
    :<|> pure
#endif
#if MIN_VERSION_servant(0,20,3)
    :<|> (\n -> pure $ if n == "known" then WidgetOk (Widget "known" 42) else WidgetMissing n)
#endif

testApp :: Application
testApp = serve (Proxy @TestAPI) testServer

main :: IO ()
main = hspec $ describe "Jordan.Servant.Server" $ do
  it "parses ReportingRequestBody (skipping extra keys) and returns PlainJordanJSON" $ do
    let req =
          (setPath defaultRequest "/echo")
            { requestMethod = methodPost,
              requestHeaders = [(hContentType, "application/json")]
            }
        body = "{\"widgetName\":\"bolt\",\"extra\":[1,2,3],\"widgetQty\":5}"
    res <- runSession (srequest (SRequest req body)) testApp
    simpleStatus res `shouldBe` toEnum 200
    lookup hContentType (simpleHeaders res) `shouldBe` Just "application/json"
    parseFast (LBS.toStrict (simpleBody res)) `shouldBe` Right (Widget "bolt" 5)

  it "returns 400 with application/vnd.jordan.body-error+json on bad ReportingRequestBody" $ do
    let req =
          (setPath defaultRequest "/echo")
            { requestMethod = methodPost,
              requestHeaders = [(hContentType, "application/json")]
            }
        body = "{\"widgetName\":\"bolt\"}"
    res <- runSession (srequest (SRequest req body)) testApp
    simpleStatus res `shouldBe` toEnum 400
    lookup hContentType (simpleHeaders res) `shouldBe` Just "application/vnd.jordan.body-error+json"

  it "returns 415 on unsupported Content-Type for ReportingRequestBody" $ do
    let req =
          (setPath defaultRequest "/echo")
            { requestMethod = methodPost,
              requestHeaders = [(hContentType, "text/plain")]
            }
    res <- runSession (srequest (SRequest req "hello")) testApp
    simpleStatus res `shouldBe` toEnum 415

  it "handles OptionalJordanQuery when absent and when present" $ do
    resAbsent <- runSession (srequest (SRequest (setPath defaultRequest "/query-opt") "")) testApp
    simpleStatus resAbsent `shouldBe` toEnum 200
    simpleBody resAbsent `shouldBe` toJSONViaBuilder (Nothing :: Maybe Widget)

    resPresent <-
      runSession
        (srequest (SRequest (setPath defaultRequest "/query-opt?w[widgetName]=nut&w[widgetQty]=9") ""))
        testApp
    simpleStatus resPresent `shouldBe` toEnum 200
    parseFast (LBS.toStrict (simpleBody resPresent)) `shouldBe` Right (Just (Widget "nut" 9))

  it "handles RequiredJordanQuery when valid and returns 400 when missing" $ do
    resOk <-
      runSession
        (srequest (SRequest (setPath defaultRequest "/query-req?w[widgetName]=pin&w[widgetQty]=3") ""))
        testApp
    simpleStatus resOk `shouldBe` toEnum 200
    parseFast (LBS.toStrict (simpleBody resOk)) `shouldBe` Right (Widget "pin" 3)

    resMissing <- runSession (srequest (SRequest (setPath defaultRequest "/query-req") "")) testApp
    simpleStatus resMissing `shouldBe` toEnum 400
    lookup hContentType (simpleHeaders resMissing) `shouldBe` Just "application/vnd.jordan.query-error+json"

#if MIN_VERSION_servant(0,20,2)
  it "handles Servant DeepQuery via ViaJordan" $ do
    res <-
      runSession
        (srequest (SRequest (setPath defaultRequest "/deep?w[widgetName]=gear&w[widgetQty]=8") ""))
        testApp
    simpleStatus res `shouldBe` toEnum 200
    parseFast (LBS.toStrict (simpleBody res)) `shouldBe` Right (Widget "gear" 8)
#endif

#if MIN_VERSION_servant(0,20,3)
  it "handles MultiVerb endpoints with bare ADT constructors via ViaJordan" $ do
    res200 <- runSession (srequest (SRequest (setPath defaultRequest "/multi/known") "")) testApp
    simpleStatus res200 `shouldBe` toEnum 200
    parseFast (LBS.toStrict (simpleBody res200)) `shouldBe` Right (Widget "known" 42)

    res404 <- runSession (srequest (SRequest (setPath defaultRequest "/multi/other") "")) testApp
    simpleStatus res404 `shouldBe` toEnum 404
    parseFast (LBS.toStrict (simpleBody res404)) `shouldBe` Right ("other" :: Text)
#endif
