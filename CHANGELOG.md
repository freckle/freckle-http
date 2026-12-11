## [_Unreleased_](https://github.com/freckle/freckle-http/compare/v0.5.0.0...main)

## [v0.5.0.0](https://github.com/freckle/freckle-http/compare/v0.4.1.0...v0.5.0.0)

- Remove memcached from the generic caching API. `Freckle.App.Http.Cache`,
  `.InProcess` and `.State` no longer depend on `freckle-memcached` or
  `memcache`.
  - Add `Freckle.App.Http.Cache.Key` and `Freckle.App.Http.Cache.TTL`, which
    define `CacheKey` and `CacheTTL`. `Freckle.App.Http.Cache` re-exports
    `CacheKey`, `CacheTTL`, `cacheTTL` and `fiveMinuteTTL`.
  - **Breaking**: `HttpCacheSettings`, `HttpCache` and `CachedResponse` now use
    these types instead of the ones from `Freckle.App.Memcached`. Use
    `Freckle.App.Http.Cache.cacheTTL` and `fiveMinuteTTL` in place of the
    `freckle-memcached` equivalents.
  - Add `Freckle.App.Http.Cache.Codec.serialisedHttpCodec`, the codec the
    in-process and memcached caches share. `memcachedHttpCodec` is now an alias.
- Add a `memcached` cabal flag, on by default, which controls
  `Freckle.App.Http.Cache.Memcached` and the `freckle-memcached` and `memcache`
  dependencies. Disable it (`flags: freckle-http: memcached: false` in
  `stack.yaml`) to drop both.

## [v0.4.1.0](https://github.com/freckle/freckle-http/compare/v0.4.0.0...v0.4.1.0)

- Add `Freckle.App.Http.Cache.InProcess`, an in-memory, size-bounded cache

## [v0.4.0.0](https://github.com/freckle/freckle-http/compare/v0.3.1.0...v0.4.0.0)

- Add `HttpCacheSettings{cacheByHeaders}`

## [v0.3.1.0](https://github.com/freckle/freckle-http/compare/v0.3.0.1...v0.3.1.0)

- Add `HttpCacheSettings{forceTTL}`

## [v0.3.0.1](https://github.com/freckle/freckle-http/tree/v0.3.0.1)

Metadata change only; moved to new source repository.

## [v0.3.0.0](https://github.com/freckle/freckle-app/compare/freckle-http-v0.2.0.0...freckle-http-v0.3.0.0)

- Update `HttpCache.set` to accept TTL (and use it in memcached implementation)

## [v0.2.0.0](https://github.com/freckle/freckle-app/compare/freckle-http-v0.1.0.0...freckle-http-v0.2.0.0)

`MonadHttp.httpLbs` has a `HasCallStack` constraint, and instances throw `AnnotatedException`

Breaking change: `httpStubbed` is now monadic rather than pure. Its errors are thrown into `IO` as
`AnnotatedException`-wrapped `NoStubsMatched`.

## [v0.1.0.0](https://github.com/freckle/freckle-app/compare/freckle-http-v0.0.0.0...freckle-http-v0.1.0.0)

Removes `Freckle.App.HttpSpec` which had been included by mistake.

## [v0.0.0.0](https://github.com/freckle/freckle-app/tree/freckle-http-v0.0.0.0/freckle-http)

First release, sprouted from `freckle-app-1.19.0.0`.
