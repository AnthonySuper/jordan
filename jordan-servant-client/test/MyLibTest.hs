{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Main (main) where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import GHC.Generics (Generic)
import Jordan (FromJSON, ToJSON)
import Jordan.Servant
import Jordan.Servant.Client ()
import Jordan.Servant.Server ()
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.Wai.Handler.Warp (testWithApplication)
import Servant.API
import Servant.Client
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
main = hspec $ around (testWithApplication (pure testApp)) $ describe "Jordan.Servant.Client" $ do
  it "round-trips ReportingRequestBody, JordanQuery', DeepQuery, and MultiVerb over HTTP" $ \port -> do
    mgr <- newManager defaultManagerSettings
    let env = mkClientEnv mgr (BaseUrl Http "127.0.0.1" port "")
        echoC
          :<|> optC
          :<|> reqC
#if MIN_VERSION_servant(0,20,2)
          :<|> deepC
#endif
#if MIN_VERSION_servant(0,20,3)
          :<|> multiC
#endif
          = client (Proxy @TestAPI)
        w = Widget "sprocket" 11

    runClientM (echoC w) env `shouldReturn` Right w
    runClientM (optC Nothing) env `shouldReturn` Right (ViaJordan Nothing)
    runClientM (optC (Just w)) env `shouldReturn` Right (ViaJordan (Just w))
    runClientM (reqC w) env `shouldReturn` Right (ViaJordan w)
#if MIN_VERSION_servant(0,20,2)
    runClientM (deepC (ViaJordan w)) env `shouldReturn` Right (ViaJordan w)
#endif
#if MIN_VERSION_servant(0,20,3)
    runClientM (multiC "known") env `shouldReturn` Right (WidgetOk (Widget "known" 42))
    runClientM (multiC "nope") env `shouldReturn` Right (WidgetMissing "nope")
#endif
