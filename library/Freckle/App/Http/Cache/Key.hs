module Freckle.App.Http.Cache.Key
  ( CacheKey
  , cacheKey
  , fromCacheKey
  , md5CacheKey
  ) where

import Prelude

import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BSL
import Data.Digest.Pure.MD5 qualified as Digest
import Data.Hashable (Hashable)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T

newtype CacheKey = CacheKey Text
  deriving stock (Show)
  deriving newtype (Eq, Hashable)

cacheKey :: Text -> CacheKey
cacheKey = CacheKey

fromCacheKey :: CacheKey -> ByteString
fromCacheKey (CacheKey t) = T.encodeUtf8 t

-- | Build a 'CacheKey' from the MD5 digest of any 'Show'able
md5CacheKey :: Show a => a -> CacheKey
md5CacheKey =
  cacheKey
    . T.pack
    . show
    . Digest.md5
    . BSL.fromStrict
    . T.encodeUtf8
    . T.pack
    . show
