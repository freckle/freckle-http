module Freckle.App.Http.Cache.Memcached
  ( memcachedHttpCacheSettings
  , memcachedHttpCodec
  , memcachedHttpCache
  ) where

import Prelude

import Blammo.Logging (MonadLogger, logDebugNS, logWarnNS)
import Control.Exception.Annotated.UnliftIO (throwWithCallStack, try)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (MonadReader)
import Data.Text.Encoding qualified as T
import Data.Text.Encoding.Error qualified as T
import Data.Time (getCurrentTime)
import Database.Memcache.Types (Value)
import Freckle.App.Http.Cache
import Freckle.App.Http.Cache.Codec (serialisedHttpCodec)
import Freckle.App.Http.Cache.Key (fromCacheKey)
import Freckle.App.Memcached (HasMemcachedClient)
import Freckle.App.Memcached.CacheKey qualified as Memcached
import Freckle.App.Memcached.CacheTTL qualified as Memcached
import Freckle.App.Memcached.Client qualified as Memcached
import GHC.Stack (HasCallStack)
import OpenTelemetry.Trace.Monad (MonadTracer (..))
import UnliftIO (MonadUnliftIO)

memcachedHttpCacheSettings
  :: forall m env
   . ( HasMemcachedClient env
     , MonadLogger m
     , MonadReader env m
     , MonadTracer m
     , MonadUnliftIO m
     )
  => CacheTTL
  -- ^ Default TTL, used when @max-age@ is not present
  -> HttpCacheSettings m Value
memcachedHttpCacheSettings defaultTTL =
  HttpCacheSettings
    { shared = True
    , cacheable = const True
    , cacheByHeaders = []
    , forceTTL = Nothing
    , defaultTTL
    , getCurrentTime = liftIO getCurrentTime
    , logDebug = logDebugNS "http.cache"
    , logWarn = logWarnNS "http.cache"
    , codec = memcachedHttpCodec
    , cache = memcachedHttpCache
    }

memcachedHttpCodec :: HttpCacheCodec Value
memcachedHttpCodec = serialisedHttpCodec

memcachedHttpCache
  :: forall m env
   . ( HasMemcachedClient env
     , MonadReader env m
     , MonadTracer m
     , MonadUnliftIO m
     )
  => HttpCache m Value
memcachedHttpCache =
  HttpCache
    { get = \k -> try $ Memcached.get =<< toMemcachedKey k
    , set = \k v t -> try $ do
        key <- toMemcachedKey k
        Memcached.set key v $ toMemcachedTTL t
    , evict = \k -> try $ Memcached.delete =<< toMemcachedKey k
    }

toMemcachedKey :: (MonadIO m, HasCallStack) => CacheKey -> m Memcached.CacheKey
toMemcachedKey =
  either (throwWithCallStack . userError) pure
    . Memcached.cacheKey
    . T.decodeUtf8With T.lenientDecode
    . fromCacheKey

toMemcachedTTL :: CacheTTL -> Memcached.CacheTTL
toMemcachedTTL = Memcached.cacheTTL . fromIntegral
