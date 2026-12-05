{-# LANGUAGE TypeApplications #-}

module Bevel.Data.CommandSpec
  ( spec,
  )
where

import Bevel.Data.Command
import Bevel.Data.Command.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Command
