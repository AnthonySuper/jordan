{-# LANGUAGE DataKinds #-}
{-# LANGUAGE EmptyDataDecls #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Jordan.Servant
  ( JordanJSON,
    PlainJordanJSON,
    ReportingRequestBody,
    JordanQuery',
    RequiredJordanQuery,
    OptionalJordanQuery,
    ViaJordan (..),
  )
where

import qualified Data.ByteString.Lazy as LBS
import Data.Proxy (Proxy (..))
import Jordan.FromJSON.Class (FromJSON (..))
import Jordan.FromJSON.Fast (parseFast)
import Jordan.Servant.Query
  ( JordanQuery',
    OptionalJordanQuery,
    RequiredJordanQuery,
  )
import Jordan.Servant.Response (ViaJordan (..))
import Jordan.ToJSON.Builder (toJSONViaBuilder)
import Jordan.ToJSON.Class (ToJSON (..))
import Network.HTTP.Media.MediaType ((//), (/:))
import Servant.API
  ( Accept (..),
    HasLink (..),
    MimeRender (..),
    MimeUnrender (..),
    type (:>),
  )

-- | Servant content type that lets you render or parse via Jordan.
--
-- Note: It is generally better to use 'ViaJordan' or 'PlainJordanJSON' instead.
-- However, you might want to slowly migrate your API to Jordan while negotiating
-- a custom media type parameter.
data JordanJSON

-- | Jordan JSON will have a content type of @ application/json; haskell-encoder=jordan; encoding=utf-8 @.
-- This allows you to conditionally request the Jordanified response.
instance Accept JordanJSON where
  contentType Proxy = "application" // "json" /: ("haskell-encoder", "jordan") /: ("encoding", "utf-8")
  contentTypes p@Proxy =
    pure (contentType p)
      <> pure (("application" // "json") /: ("encoding", "utf-8"))
      <> pure ("application" // "json")

-- | Uses 'Jordan.toJSONViaBuilder'
instance (ToJSON a) => MimeRender JordanJSON a where
  mimeRender Proxy = toJSONViaBuilder

-- | Parses via Jordan's fast byte-scanning parser ('parseFast').
instance (FromJSON a) => MimeUnrender JordanJSON a where
  mimeUnrender Proxy = parseFast . LBS.toStrict
  mimeUnrenderWithType Proxy _ = parseFast . LBS.toStrict

-- | Standard @application/json@ content type backed by Jordan's fast parser
-- ('parseFast') and builder ('toJSONViaBuilder').
--
-- Useful with 'Servant.API.MultiVerb.RespondAs' or standard verbs when you want
-- standard @application/json@ headers without wrapping types in 'ViaJordan'.
data PlainJordanJSON

instance Accept PlainJordanJSON where
  contentType Proxy = "application" // "json"
  contentTypes p@Proxy =
    pure (contentType p)
      <> pure (("application" // "json") /: ("charset", "utf-8"))

instance (ToJSON a) => MimeRender PlainJordanJSON a where
  mimeRender Proxy = toJSONViaBuilder

instance (FromJSON a) => MimeUnrender PlainJordanJSON a where
  mimeUnrender Proxy = parseFast . LBS.toStrict
  mimeUnrenderWithType Proxy _ = parseFast . LBS.toStrict

-- | A parameter for use with Servant, which lets you parse the request body or report parse errors to the user.
-- It is different from using the existing ReqBody param from Servant in that it will give a detailed report of why the format of the request
-- body was wrong if need be.
--
-- This will use 'Jordan.parseJSONReporting' for its work.
-- This is generally a little slower than direct attoparsec parsing, but avoids us having to parse twice.
data ReportingRequestBody a

instance HasLink sub => HasLink (ReportingRequestBody a :> sub) where
  type MkLink (ReportingRequestBody a :> sub) r = MkLink sub r
  toLink toA (Proxy :: Proxy (ReportingRequestBody a :> sub)) = toLink toA (Proxy @sub)
