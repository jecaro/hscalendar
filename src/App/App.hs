-- | Application global read only state shared by the executables. Each one
-- can extend it with its own environment
module App.App
  ( App (..),
    HasConnPool (..),
    HasConfig (..),
    logException,
    initAppAndRun,
    runDB,
  )
where

import App.Config
  ( Config (..),
    DbBackend (..),
    backend,
    connectionString,
    dbConfig,
    getConfig,
    nbConnections,
  )
import Data.Yaml (prettyPrintParseException)
import Database.Persist.Postgresql (withPostgresqlPool)
import Database.Persist.Sql (ConnectionPool, SqlPersistM, runSqlPersistMPool)
import Database.Persist.Sqlite (withSqlitePool)
import RIO
import RIO.Orphans ()
import RIO.Text as Text (pack)

-- | The app data
data App = App
  { -- | The log function
    appLogFunc :: !LogFunc,
    -- | The connexion pool
    appConnPool :: !ConnectionPool,
    -- | The configuration file
    appConfig :: !Config
  }

-- | Constraint for functions doing sql requests
class HasConnPool env where
  connPoolL :: Lens' env ConnectionPool

instance HasConnPool App where
  connPoolL = lens appConnPool (\x y -> x {appConnPool = y})

instance HasLogFunc App where
  logFuncL = lens appLogFunc (\x y -> x {appLogFunc = y})

-- | Constraint for functions needing access to the config
class HasConfig env where
  configL :: Lens' env Config

instance HasConfig App where
  configL = lens appConfig (\x y -> x {appConfig = y})

-- | Print an exception
logException :: (MonadIO m, MonadReader env m, HasLogFunc env, Show a) => a -> m ()
logException = logError . displayShow

-- | Init the application and run the rio actions
initAppAndRun :: (MonadUnliftIO m) => Bool -> LogLevel -> RIO App b -> m b
initAppAndRun verbose level actions = do
  logOptions <- setLogMinLevel level <$> logOptionsHandle stderr verbose
  -- Read config file with logger
  withLogFunc logOptions $ \lf ->
    try (runRIO lf getConfig)
      >>= \case
        -- Error with the config file end of the program
        Left e -> runRIO lf $ do
          logError $ display $ Text.pack (prettyPrintParseException e)
          liftIO exitFailure
        -- Got config file carry on
        Right config ->
          -- Create the sql pool with RIO to handle log
          runRIO lf $ withPool $ \pool -> do
            -- Initialize the application
            let app =
                  App
                    { appLogFunc = lf,
                      appConnPool = pool,
                      appConfig = config
                    }

            -- Run the app, handle exceptions
            logDebug $ "Start app with config: " <> displayShow config
            liftIO
              $ runRIO app
              $ catch
                actions
                ( \e -> do
                    logError ("Error: " <> display (e :: SomeException))
                    liftIO exitFailure
                )
          where
            withPool =
              let dbConfig' = config ^. dbConfig
                  connectionStringTxt = dbConfig' ^. connectionString
                  connectionStringBS = encodeUtf8 connectionStringTxt
                  nbConnections' = dbConfig' ^. nbConnections
               in case dbConfig' ^. backend of
                    Sqlite -> withSqlitePool connectionStringTxt nbConnections'
                    Postgresql -> withPostgresqlPool connectionStringBS nbConnections'

-- | Run sql actions with the pool
runDB :: (HasConnPool env) => SqlPersistM a -> RIO env a
runDB actions = do
  pool <- view connPoolL
  liftIO $ runSqlPersistMPool actions pool
