{-# LANGUAGE NumericUnderscores #-}
module NoodleOS.RateLimit
  ( RateLimiter
  , RateLimiters(..)
  , new
  , newRateLimiters
  , check
  , sweep
  , sweepAll
  ) where

import NoodleOS.Prelude


data RateLimiter = RateLimiter
  { maxRequests :: !Int
  , window      :: !NominalDiffTime
  , store       :: !(TVar (Map Text [UTCTime]))
  }


-- | Create a rate limiter allowing at most `maxR` requests per `win` seconds.
new :: Int -> NominalDiffTime -> IO RateLimiter
new maxR win = RateLimiter maxR win <$> newTVarIO mempty


-- | Returns True (allowed) or False (rate-limited).
-- Uses a sliding window: only timestamps within the last `window` seconds count.
-- The per-key list is bounded by maxRequests elements.
check :: RateLimiter -> Text -> IO Bool
check rl key = do
  now <- time_now
  atomically do
    m <- readTVar rl.store
    let ts     = fromMaybe [] (map_lookup key m)
        cutoff = time_add (negate rl.window) now
        recent = filter (> cutoff) ts
        ok     = not (atLeast rl.maxRequests recent)
    if ok
      then do
        writeTVar rl.store (map_insert key (now : recent) m)
        pure True
      else pure False


-- | True when the list has at least @n@ elements.  Short-circuits at @n@
-- so it is O(min(n, length xs)) instead of O(n).
atLeast :: Int -> [a] -> Bool
atLeast 0 _      = True
atLeast _ []     = False
atLeast n (_:xs) = atLeast (n - 1) xs


-- | Evict all stale entries from a single rate limiter.
sweep :: RateLimiter -> IO ()
sweep rl = do
  now <- time_now
  atomically do
    let cutoff = time_add (negate rl.window) now
    modifyTVar' rl.store (map_filter (any (> cutoff)))


-- | Evict stale entries from every limiter.
sweepAll :: RateLimiters -> IO ()
sweepAll rls = traverse_ sweep
  [ rls.login, rls.sharedLink, rls.upload
  , rls.download, rls.search, rls.global ]


data RateLimiters = RateLimiters
  { login      :: !RateLimiter  -- brute-force: 20/min
  , sharedLink :: !RateLimiter  -- DDoS / enumeration: 300/min
  , upload     :: !RateLimiter  -- disk / bandwidth exhaustion: 30/min
  , download   :: !RateLimiter  -- bandwidth exhaustion: 120/min
  , search     :: !RateLimiter  -- CPU exhaustion (recursive FS scan): 20/min
  , global     :: !RateLimiter  -- general per-IP cap: 1000/min
  }


newRateLimiters :: IO RateLimiters
newRateLimiters = RateLimiters
  <$> new 20   60   -- login:      brute-force protection
  <*> new 300  60   -- sharedLink: enumeration / DDoS protection
  <*> new 30   60   -- upload:     disk / bandwidth exhaustion
  <*> new 3000 60   -- download:   ~60 pages of thumbnails/min (50 req/page)
  <*> new 300  60   -- search:     htmx fires on each keystroke; 5/s headroom
  <*> new 5000 60   -- global:     headroom for thumbnail-heavy browsing sessions
