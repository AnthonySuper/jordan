{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import GHC.Generics (Generic)
import Jordan (FromJSON, ToJSON)
import Jordan.Servant
import qualified Jordan.Servant.Query.ParseSpec as PS
import qualified Jordan.Servant.Query.RoundtripSpec as RTS
import Network.HTTP.Media ((//))
import Servant.API
import Test.Hspec
#if MIN_VERSION_servant(0,20,2)
import Servant.API.QueryString (FromDeepQuery (..), ToDeepQuery (..))
#endif
#if MIN_VERSION_servant(0,20,3)
import qualified Generics.SOP as GSOP
import Servant.API.MultiVerb (AsUnion (..), GenericAsUnion (..), Respond)
import Servant.Links (linkURI, safeLink)
#endif

data Item = Item {itemName :: Text, itemCount :: Int}
  deriving (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

#if MIN_VERSION_servant(0,20,3)
type ItemResponses =
  '[ Respond 200 "ok" (ViaJordan Item),
     Respond 404 "missing" (ViaJordan Text)
   ]

data ItemResult
  = ItemFound Item
  | ItemMissing Text
  deriving (Show, Eq, Generic)
  deriving (AsUnion ItemResponses) via (GenericAsUnion ItemResponses ItemResult)

instance GSOP.Generic ItemResult

type QueryLinkAPI = "items" :> OptionalJordanQuery "q" Item :> Get '[JSON] (ViaJordan [Item])
type ReqQueryLinkAPI = "items" :> RequiredJordanQuery "q" Item :> Get '[JSON] (ViaJordan [Item])
#endif

main :: IO ()
main = hspec $ do
  PS.spec
  RTS.spec
  describe "Jordan.Servant" $ do
    it "round-trips ViaJordan via MimeRender/MimeUnrender JSON (skipping extra keys)" $ do
      let val = ViaJordan (Item "widget" 3)
          encoded = mimeRender (Proxy @JSON) val
      mimeUnrender (Proxy @JSON) encoded `shouldBe` Right val
      mimeUnrender (Proxy @JSON) "{\"itemName\":\"widget\",\"extra\":{\"nested\":[1,2,3]},\"itemCount\":3}"
        `shouldBe` Right val

    it "round-trips PlainJordanJSON with standard application/json content type" $ do
      let val = Item "gadget" 7
          encoded = mimeRender (Proxy @PlainJordanJSON) val
      contentType (Proxy @PlainJordanJSON) `shouldBe` ("application" // "json")
      mimeUnrender (Proxy @PlainJordanJSON) encoded `shouldBe` Right val

#if MIN_VERSION_servant(0,20,2)
    it "round-trips ViaJordan through FromDeepQuery / ToDeepQuery" $ do
      let val = ViaJordan (Item "bolt" 12)
          params = toDeepQuery val
      fromDeepQuery params `shouldBe` Right val
#endif

#if MIN_VERSION_servant(0,20,3)
    it "derives MultiVerb AsUnion without wrapping ADT constructors in ViaJordan" $ do
      let found = ItemFound (Item "nut" 5)
          missing = ItemMissing "not found"
      fromUnion @ItemResponses (toUnion @ItemResponses found) `shouldBe` found
      fromUnion @ItemResponses (toUnion @ItemResponses missing) `shouldBe` missing

    it "generates safeLinks for OptionalJordanQuery and RequiredJordanQuery" $ do
      let lNone = show $ linkURI $ safeLink (Proxy @QueryLinkAPI) (Proxy @QueryLinkAPI) Nothing
          lSome = show $ linkURI $ safeLink (Proxy @QueryLinkAPI) (Proxy @QueryLinkAPI) (Just (Item "bolt nut" 2))
          lReq = show $ linkURI $ safeLink (Proxy @ReqQueryLinkAPI) (Proxy @ReqQueryLinkAPI) (Item "bolt" 2)
      lNone `shouldBe` "items"
      lSome `shouldBe` "items?q%5BitemName%5D=bolt%20nut&q%5BitemCount%5D=2"
      lReq `shouldBe` "items?q%5BitemName%5D=bolt&q%5BitemCount%5D=2"
#endif
