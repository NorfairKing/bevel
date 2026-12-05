{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Bevel.CLI.OptParse
  ( getInstructions,
    Instructions (..),
    Dispatch (..),
    Settings (..),
  )
where

import Autodocodec
import Bevel.API.Server.Data
import Control.Applicative
import Control.Monad.Logger
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word
import OptEnvConf
import Path
import Path.IO
import Paths_bevel_cli (version)
import Servant.Client

getInstructions :: IO Instructions
getInstructions = runSettingsParser version "bevel command-line interface"

data Instructions
  = Instructions !Dispatch !Settings

instance HasParser Instructions where
  settingsParser = parseInstructions

{-# ANN parseInstructions ("NOCOVER" :: String) #-}
parseInstructions :: Parser Instructions
parseInstructions = do
  subEnv_ "bevel" $
    withConfigurableYamlConfig (xdgYamlConfigFile "bevel") $
      Instructions
        <$> settingsParser
        <*> settingsParser

-- | A product type for the settings that are common across commands
data Settings = Settings
  { settingsBaseUrl :: !(Maybe BaseUrl),
    settingsUsername :: !(Maybe Username),
    settingsMaxOptions :: !Word8,
    settingsDbFile :: !(Path Abs File),
    settingsLogLevel :: !LogLevel
  }

instance HasParser Settings where
  settingsParser = parseSettings

{-# ANN parseSettings ("NOCOVER" :: String) #-}
parseSettings :: Parser Settings
parseSettings = do
  settingsBaseUrl <-
    optional $
      mapIO parseBaseUrl $
        setting
          [ help "server base url",
            reader str,
            name "server-url",
            metavar "URL"
          ]
  settingsUsername <-
    optional $
      setting
        [ help "user name",
          reader $ eitherReader (parseUsernameOrErr . T.pack),
          name "username",
          metavar "USERNAME"
        ]
  settingsMaxOptions <-
    setting
      [ help "maximum number of options to show when selecting",
        reader auto,
        name "max-options",
        value 15,
        metavar "INT"
      ]
  settingsDbFile <-
    choice
      [ filePathSetting
          [ help "path to the database file",
            name "database"
          ],
        runIO getDefaultClientDatabase
      ]
  settingsLogLevel <-
    setting
      [ help "minimal severity of log messages",
        reader $ maybeReader $ \case
          "Debug" -> Just LevelDebug
          "Info" -> Just LevelInfo
          "Warn" -> Just LevelWarn
          "Error" -> Just LevelError
          _ -> Nothing,
        name "log-level",
        value LevelWarn,
        metavar "LOG_LEVEL"
      ]
  pure Settings {..}

getDefaultClientDatabase :: IO (Path Abs File)
getDefaultClientDatabase = do
  dataDir <- getDefaultDataDir
  resolveFile dataDir "history.sqlite3"

getDefaultDataDir :: IO (Path Abs Dir)
getDefaultDataDir = getXdgDir XdgData (Just [reldir|bevel|])

-- | A sum type for the commands and their specific settings
--
-- The password is only parsed for the commands that use it, because parsing
-- it reads the password file, and 'bevel migrate' must work before that file
-- exists: the home-manager module runs it during activation, which at boot
-- happens before agenix has decrypted the password.
data Dispatch
  = DispatchMigrate
  | DispatchRegister !(Maybe Text)
  | DispatchLogin !(Maybe Text)
  | DispatchSync !(Maybe Text)
  | DispatchLast

instance HasParser Dispatch where
  settingsParser = parseDispatch

{-# ANN parseDispatch ("NOCOVER" :: String) #-}
parseDispatch :: Parser Dispatch
parseDispatch = do
  commands
    [ command "migrate" "apply any pending database migrations" $ pure DispatchMigrate,
      command "register" "register an account" $ DispatchRegister <$> parsePassword,
      command "login" "authenticate an account" $ DispatchLogin <$> parsePassword,
      command "sync" "synchronise commands" $ DispatchSync <$> parsePassword,
      command "last" "show the most recent command" $ pure DispatchLast
    ]

{-# ANN parsePassword ("NOCOVER" :: String) #-}
parsePassword :: Parser (Maybe Text)
parsePassword =
  optional $
    secretTextFileOrBareSetting
      [ help "password",
        name "password",
        metavar "PASSWORD"
      ]

instance HasCodec LogLevel where
  codec =
    stringConstCodec
      [ (LevelDebug, "Debug"),
        (LevelInfo, "Info"),
        (LevelWarn, "Warn"),
        (LevelError, "Error")
      ]
