module Freckle.App.Http.Cache.TTL
  ( CacheTTL
  , cacheTTL
  , fromCacheTTL
  , fiveMinuteTTL
  ) where

import Prelude

import Codec.Serialise (Serialise (..))
import Data.Word (Word32)

-- | A time to live, in seconds
newtype CacheTTL = CacheTTL Int
  deriving stock (Show)
  deriving newtype (Eq, Ord, Enum, Num, Real, Integral, Serialise)

cacheTTL :: Int -> CacheTTL
cacheTTL = CacheTTL

-- | The TTL in seconds, clamped to the range of 'Word32'
fromCacheTTL :: CacheTTL -> Word32
fromCacheTTL (CacheTTL i)
  | i < fromIntegral minWord = minWord
  | i > fromIntegral maxWord = maxWord
  | otherwise = fromIntegral i
 where
  minWord :: Word32
  minWord = minBound

  maxWord :: Word32
  maxWord = maxBound

-- | Standard 5 minute time to live
fiveMinuteTTL :: CacheTTL
fiveMinuteTTL = cacheTTL $ 5 * 60
