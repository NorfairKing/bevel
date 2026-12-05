{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Bevel.CLI
  ( bevelCLI,
    completeCliMigrations,
  )
where

import Bevel.CLI.Commands as Commands
import qualified Data.Text as T
import Database.Persist.Sqlite
import Network.HTTP.Client as HTTP
import Network.HTTP.Client.TLS as HTTP
import Path
import Path.IO
import System.Exit
import System.FileLock
import UnliftIO

bevelCLI :: IO ()
bevelCLI = do
  Instructions dispatch Settings {..} <- getInstructions
  mCenv <- forM settingsBaseUrl $ \burl -> do
    man <- HTTP.newManager HTTP.tlsManagerSettings
    pure $ mkClientEnv man burl
  ensureDir $ parent settingsDbFile
  let withPool :: SharedExclusive -> (ConnectionPool -> LoggingT IO ()) -> IO ()
      withPool lockType func =
        -- Block until locking succeeds
        withFileLock (concat [fromAbsFile settingsDbFile, ".lock"]) lockType $ \_ ->
          runStderrLoggingT $
            filterLogger (\_ ll -> ll >= settingsLogLevel) $
              withSqlitePool (T.pack (fromAbsFile settingsDbFile)) 1 func
  let migrateDb :: ConnectionPool -> LoggingT IO ()
      migrateDb = void . runSqlPool (completeCliMigrations False)
  let runC mPassword lockType func =
        withPool lockType $ \pool -> do
          migrateDb pool
          let env =
                Env
                  { envClientEnv = mCenv,
                    envUsername = settingsUsername,
                    envPassword = mPassword,
                    envMaxOptions = settingsMaxOptions,
                    envConnectionPool = pool
                  }
          runReaderT func env
  case dispatch of
    DispatchMigrate -> withPool Exclusive migrateDb
    DispatchRegister mPassword -> runC mPassword Shared Commands.register
    DispatchLogin mPassword -> runC mPassword Shared Commands.login
    DispatchSync mPassword -> runC mPassword Exclusive Commands.sync
    DispatchLast -> runC Nothing Shared Commands.lastDir

completeCliMigrations :: (MonadUnliftIO m, MonadLogger m) => Bool -> SqlPersistT m ()
completeCliMigrations quiet = do
  logInfoN "Running automatic migrations"
  (if quiet then void . runMigrationQuiet else runMigration) automaticClientMigrations
    `catch` ( \case
                PersistError t -> liftIO $ die $ T.unpack t
                e -> throwIO e
            )
  logInfoN "Autmatic migrations done, starting application-specific migrations."
  setUpIndices
  logInfoN "Migrations done."

-- | The indices the history is read through, and the ones it no longer is.
--
-- Each of these is paid for on the way in, on every command, so an index that
-- nothing reads is not merely idle.  Keep this in step with what actually
-- queries the history: `bevel-select`, `Sync`, and `lastDir`.
setUpIndices :: (MonadIO m) => SqlPersistT m ()
setUpIndices = do
  -- Paging the history most recent first, for 'bevel-select repeat' and for
  -- 'lastDir'.
  rawExecute "CREATE INDEX IF NOT EXISTS command_begin ON command (begin DESC)" []
  -- The same, for 'bevel-select cd', which asks only for this user on this
  -- host.
  rawExecute "CREATE INDEX IF NOT EXISTS command_user_host_begin ON command (user, host, begin DESC)" []
  -- The same, for 'bevel-select repeat-local', which asks only for this
  -- directory.
  rawExecute "CREATE INDEX IF NOT EXISTS command_workdir_begin ON command (workdir, begin DESC)" []
  -- Finding what has been synced, and what has not, in 'Sync'.
  rawExecute "CREATE INDEX IF NOT EXISTS command_server_id ON command (server_id)" []
  -- Nothing selects a command by its text or by its exit status, so these two
  -- were only ever written to.  Dropping them takes about thirty megabytes off
  -- a history of eight hundred thousand commands, and two index writes off
  -- every command gathered: the exit one was written twice, since the status
  -- goes from null to a value when the command finishes and the entry moves.
  rawExecute "DROP INDEX IF EXISTS command_text" []
  rawExecute "DROP INDEX IF EXISTS command_exit" []
