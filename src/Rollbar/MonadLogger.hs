module Rollbar.MonadLogger
  ( reportErrorS
  ) where

import Data.Aeson (Value)
import Data.Text qualified as T
import GHC.Exception (CallStack)
import Network.HTTP.Conduit (Manager)

import Rollbar qualified

-- | report errors to rollbar.com and log them with monad-logger
reportErrorS ::
  Manager ->
  Rollbar.Settings ->
  Rollbar.Options ->
  -- | log section
  T.Text ->
  -- | monad-logger logging function. takes a section and a message
  (T.Text -> T.Text -> IO ()) ->
  Maybe CallStack ->
  Rollbar.ErrorLevel ->
  -- | message
  T.Text ->
  -- | arbitrary metadata attached to the item's "custom" field
  Maybe Value ->
  IO ()
reportErrorS = Rollbar.reportLoggerErrorS
