{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE EmptyDataDecls #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Jordan.Servant.Query
  ( -- * Servant Combinators
    JordanQuery',
    OptionalJordanQuery,
    RequiredJordanQuery,

    -- * Using Jordan with query strings
    -- $queries

    -- ** Parsing Queries
    parseQueryAtKey,
    parseQueryAtKeyWith,
    hasQueryAtKey,
    parseDeepQuery,
    parseDeepQueryWith,

    -- ** Rendering queries
    renderQueryAtKey,
    renderQueryAtKeyWith,
    renderDeepQuery,
    renderDeepQueryWith,
  )
where

import Data.List (foldl')
import Data.Proxy (Proxy (..))
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)
import Jordan.Servant.Query.Parse
  ( hasQueryAtKey,
    parseDeepQuery,
    parseDeepQueryWith,
    parseQueryAtKey,
    parseQueryAtKeyWith,
  )
import Jordan.Servant.Query.Render
  ( renderDeepQuery,
    renderDeepQueryWith,
    renderQueryAtKey,
    renderQueryAtKeyWith,
  )
import Jordan.ToJSON.Class (ToJSON)
import Network.HTTP.Types.URI (urlEncode)
import Servant.API (HasLink (..), SBoolI, type (:>))
import Servant.API.Modifiers (FoldRequired, Required, RequiredArgument, foldRequiredArgument)
#if MIN_VERSION_servant(0,20,3)
import Servant.Links (Link, Param (..), addQueryParam)
#endif

-- $setup
-- >>> :set -XDeriveGeneric
-- >>> :set -XOverloadedStrings
-- >>> :set -XTypeApplications
-- >>> import GHC.Generics
-- >>> import Jordan
-- >>> import Network.HTTP.Types.URI
-- >>> data Person = Person { firstName :: String, lastName :: String } deriving (Show, Read, Eq, Ord, Generic)
-- >>> instance FromJSON Person
-- >>> instance ToJSON Person

-- $queries
--
-- This module provides a way to use Jordan to parse to or render from query strings.
--
-- An example is helpful:
--
-- >>> renderQueryAtKey "person" (Person { firstName = "Rich", lastName = "Evans" })
-- [("person[firstName]",Just "Rich"),("person[lastName]",Just "Evans")]
--
-- >>> renderQuery True $ renderQueryAtKey "person" (Person { firstName = "Rich", lastName = "Evans" })
-- "?person%5BfirstName%5D=Rich&person%5BlastName%5D=Evans"
--
-- >>> parseQueryAtKey @Person "person" $ renderQueryAtKey "person" (Person { firstName = "Mike", lastName = "Stoklassa" })
-- Right (Person {firstName = "Mike", lastName = "Stoklassa"})
--
-- The format of parsed and rendered queries is designed to be \"similar enough\" to how Rails does it, which is
-- also used in several other libraries.

-- | A query argument at some key, that will be parsed via Jordan.
-- If the query needs to contain nested data, it will all be nested under the same key.
--
-- We do not support lenient queries as figuring out what to return in the case where the Jordan parser
-- would have parsed nested keys is too difficult.
data JordanQuery' (baseStr :: Symbol) (options :: [*]) (a :: *)

#if MIN_VERSION_servant(0,20,3)
instance
  forall baseStr mods a sub.
  ( KnownSymbol baseStr,
    ToJSON a,
    HasLink sub,
    SBoolI (FoldRequired mods)
  ) =>
  HasLink (JordanQuery' baseStr mods a :> sub)
  where
  type MkLink (JordanQuery' baseStr mods a :> sub) r = RequiredArgument mods a -> MkLink sub r
  toLink toA _ lnk mval =
    toLink toA (Proxy @sub) $
      foldRequiredArgument (Proxy @mods) addParams (maybe lnk addParams) mval
    where
      baseKey = T.pack (symbolVal (Proxy @baseStr))
      toParam (k, Nothing) = FlagParam (T.unpack (decodeUtf8 k))
      toParam (k, Just v) = SingleParam (T.unpack (decodeUtf8 k)) (decodeUtf8 (urlEncode False v))
      addParams :: a -> Link
      addParams val = foldl' (flip addQueryParam) lnk (map toParam (renderQueryAtKey baseKey val))
#endif

-- | A query argument that is required.
--
-- Will render an error message, in JSON format, if the query was bad in some way.
type RequiredJordanQuery (baseStr :: Symbol) (a :: *) = JordanQuery' baseStr '[Required] a

-- | A query argument that is *optional*.
--
-- Will render an error message, in JSON format, if the query was bad in some way.
type OptionalJordanQuery (baseStr :: Symbol) (a :: *) = JordanQuery' (baseStr :: Symbol) '[] (a :: *)
