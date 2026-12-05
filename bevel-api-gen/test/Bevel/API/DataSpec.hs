{-# LANGUAGE TypeApplications #-}

module Bevel.API.DataSpec
  ( spec,
  )
where

import Bevel.API.Data
import Bevel.API.Data.Gen ()
import Test.Syd
import Test.Syd.Validity
import Test.Syd.Validity.Aeson

spec :: Spec
spec = do
  genValidSpec @RegistrationForm
  jsonSpec @RegistrationForm
  genValidSpec @LoginForm
  jsonSpec @LoginForm
  genValidSpec @AuthCookie
  jsonSpec @AuthCookie
  genValidSpec @DownloadRequest
  jsonSpec @DownloadRequest
  genValidSpec @DownloadResponse
  jsonSpec @DownloadResponse
  genValidSpec @SyncRequest
  jsonSpec @SyncRequest
  genValidSpec @SyncResponse
  jsonSpec @SyncResponse
