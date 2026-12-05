{-# LANGUAGE TypeApplications #-}

module Bevel.Client.Data.DBSpec (spec) where

import Bevel.API.Server.Data.Gen ()
import Bevel.Client.Data.DB
import Test.Syd
import Test.Syd.Persistent.Sqlite
import Test.Syd.Validity
import Test.Syd.Validity.Aeson

spec :: Spec
spec = do
  sqliteMigrationSucceedsSpec "test_resources/migration.sql" automaticClientMigrations
  jsonSpec @ClientCommandId
  describe "makeClientCommand" $
    it "roundtrips with clientMakeCommand" $
      forAllValid $ \(mServerId, command) ->
        clientMakeCommand (makeClientCommand mServerId command) `shouldBe` command
