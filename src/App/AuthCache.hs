-- | Cache of successful password checks, to avoid running bcrypt on every
-- request
module App.AuthCache
  ( AuthCache,
    HasAuthCache (..),
    newAuthCache,
    cachedCheck,
  )
where

import Crypto.Hash (Digest, SHA256, hash)
import Db.Login (Login)
import Db.Password (Password, unPassword)
import RIO
import qualified RIO.Map as Map (insert, lookup)
import qualified RIO.Time as Time (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)

-- | Per login: hash of the last validated password and its expiry time
data AuthCache = MkAuthCache
  { acTtl :: !Time.NominalDiffTime,
    acEntries :: !(IORef (Map Login (Digest SHA256, Time.UTCTime)))
  }

-- | Constraint for functions using the auth cache
class HasAuthCache env where
  authCacheL :: Lens' env AuthCache

instance HasAuthCache AuthCache where
  authCacheL = id

-- | Create an empty cache whose entries live for the given duration
newAuthCache :: (MonadIO m) => Time.NominalDiffTime -> m AuthCache
newAuthCache ttl = MkAuthCache ttl <$> newIORef mempty

-- | Run the check unless the same credentials were validated recently. Only
-- successes are cached.
cachedCheck :: (HasAuthCache env) => Login -> Password -> RIO env Bool -> RIO env Bool
cachedCheck login password check = do
  MkAuthCache {acTtl, acEntries} <- view authCacheL
  now <- liftIO Time.getCurrentTime
  entries <- readIORef acEntries
  case Map.lookup login entries of
    Just (digest', expiry) | digest' == digest && now < expiry -> pure True
    _ -> do
      ok <- check
      when ok
        $ atomicModifyIORef' acEntries
        $ \m -> (Map.insert login (digest, Time.addUTCTime acTtl now) m, ())
      pure ok
  where
    -- Hashed so that neither the cache nor the comparison exposes the password
    digest :: Digest SHA256
    digest = hash (encodeUtf8 $ unPassword password)
