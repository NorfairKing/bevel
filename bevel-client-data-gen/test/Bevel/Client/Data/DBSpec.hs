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
  describe "makeUnsyncedClientCommand" $
    it "roundtrips with clientMakeCommand" $
      forAllValid $ \command ->
        clientMakeCommand (makeUnsyncedClientCommand command) `shouldBe` command
