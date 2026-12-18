-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- This module defines all application-level errors. Each error maps to a
-- corresponding HTTP error. Errors can either be handled in the backend or
-- returned to the frontend.
{-# LANGUAGE DeriveAnyClass #-}
module NoodleOS.Error
  ( NoodleOSError(..)
  , Error'(..)
  , toServerError
  )
  where

import Servant
    ( ServerError(errBody))
import Data.String (IsString(..))
import Servant.Server (err500, err400, err403)
import UnliftIO.Exception (Exception)


data NoodleOSError
  = NoodleOSError Error' String
  | HTTPError ServerError
  deriving (Show, Eq, Exception)


data Error'
  = FileExists
  | InvalidPath
  | InvalidDir
  | InvalidSession
  | InvalidSelection
  | FormatError
  | InternalError
  | TargetError
  | LocaleError
  | FailedToDecodeImage
  | FailedToEncodeImage
  | MimeTypeMissing
  | S3Error
  | SelectError
  | WriteError
  | CopyError
  | PasteError
  | LoginFailed
  | PermissionDenied
  | SignInNeeded       -- ^ a target of a backend that signs in somewhere, with nobody signed in yet
  deriving (Show, Eq)


toServerError :: NoodleOSError -> ServerError
toServerError (NoodleOSError err msg) =
  case err of
    FileExists          -> err400 { errBody = fromString msg }
    InvalidPath         -> err400 { errBody = fromString msg }
    InvalidDir          -> err400 { errBody = fromString msg }
    InvalidSession      -> err400 { errBody = fromString msg }
    InvalidSelection    -> err400 { errBody = fromString msg }
    FormatError         -> err400 { errBody = fromString msg }
    InternalError       -> err500 { errBody = fromString msg }
    TargetError         -> err500 { errBody = fromString msg }
    LocaleError         -> err400 { errBody = fromString msg }
    FailedToDecodeImage -> err500 { errBody = fromString msg }
    FailedToEncodeImage -> err500 { errBody = fromString msg }
    MimeTypeMissing     -> err400 { errBody = fromString msg }
    S3Error             -> err500 { errBody = fromString msg }
    SelectError         -> err500 { errBody = fromString msg }
    WriteError          -> err500 { errBody = fromString msg }
    CopyError           -> err500 { errBody = fromString msg }
    PasteError          -> err500 { errBody = fromString msg }
    LoginFailed         -> err500 { errBody = fromString msg }
    PermissionDenied    -> err403 { errBody = fromString msg }
    SignInNeeded        -> err403 { errBody = fromString msg }
toServerError (HTTPError err) = err
