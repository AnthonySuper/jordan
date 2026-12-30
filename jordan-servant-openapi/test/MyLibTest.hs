{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Main (main) where

import Control.Lens (ix, _Just, (^.), (^?))
import Data.OpenApi
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import GHC.Generics (Generic)
import Jordan (FromJSON, ToJSON)
import Jordan.Servant
import Jordan.Servant.OpenApi
import Network.HTTP.Media ((//))
import Servant.API
import Servant.OpenApi (toOpenApi)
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

newtype OptWidget = OptWidget {optWidgetName :: Maybe Text}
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
  "echo" :> ReportingRequestBody Widget :> Post '[JSON] (ViaJordan Widget)
    :<|> "query" :> RequiredJordanQuery "w" Widget :> Get '[JSON] (ViaJordan Widget)
#if MIN_VERSION_servant(0,20,2)
    :<|> "deep" :> DeepQuery "w" (ViaJordan Widget) :> Get '[JSON] (ViaJordan Widget)
    :<|> "deep-opt" :> DeepQuery "w" (ViaJordan OptWidget) :> Get '[JSON] (ViaJordan OptWidget)
#endif
#if MIN_VERSION_servant(0,20,3)
    :<|> "multi" :> Capture "name" Text :> MultiVerb 'GET '[JSON] WidgetMultiResponses WidgetLookup
#endif

main :: IO ()
main = hspec $ describe "Jordan.Servant.OpenApi" $ do
  let spec = toOpenApi (Proxy @TestAPI)

  it "documents ReportingRequestBody as required with 400 body-error+json response" $ do
    let mOp = spec ^? paths . ix "/echo" . post . _Just
    mOp `shouldSatisfy` (/= Nothing)
    (mOp >>= (^. requestBody) >>= (^? _Inline . required) >>= id) `shouldBe` Just True
    let mErr = mOp >>= (^? responses . responses . ix 400 . _Inline . content . ix ("application" // "vnd.jordan.body-error+json"))
    mErr `shouldSatisfy` (/= Nothing)

  it "documents JordanQuery' with StyleDeepObject and 400 query-error+json response" $ do
    let mOp = spec ^? paths . ix "/query" . get . _Just
    (mOp >>= (^? parameters . ix 0 . _Inline . style) >>= id) `shouldBe` Just StyleDeepObject
    (mOp >>= (^? parameters . ix 0 . _Inline . required) >>= id) `shouldBe` Just True
    let mErr = mOp >>= (^? responses . responses . ix 400 . _Inline . content . ix ("application" // "vnd.jordan.query-error+json"))
    mErr `shouldSatisfy` (/= Nothing)

#if MIN_VERSION_servant(0,20,2)
  it "documents Servant DeepQuery with ViaJordan as StyleDeepObject and accurate required flag" $ do
    let mOp = spec ^? paths . ix "/deep" . get . _Just
    (mOp >>= (^? parameters . ix 0 . _Inline . style) >>= id) `shouldBe` Just StyleDeepObject
    (mOp >>= (^? parameters . ix 0 . _Inline . required) >>= id) `shouldBe` Just True
    let mOptOp = spec ^? paths . ix "/deep-opt" . get . _Just
    (mOptOp >>= (^? parameters . ix 0 . _Inline . required) >>= id) `shouldBe` Just False
#endif

#if MIN_VERSION_servant(0,20,3)
  it "documents MultiVerb responses using ViaJordan schemas" $ do
    let mOp = spec ^? paths . ix "/multi/{name}" . get . _Just
    (mOp >>= (^? responses . responses . ix 200)) `shouldSatisfy` (/= Nothing)
    (mOp >>= (^? responses . responses . ix 404)) `shouldSatisfy` (/= Nothing)
#endif

  it "validates Jordan ToJSON output against Jordan-generated OpenAPI schema" $ do
    validateJordanToJSON (Widget "spring" 4) `shouldBe` []
