-- |
-- Module      : Heos.Json
-- Description : How the protocol spells booleans in JSON
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The device writes booleans as text, and not always the same way.
module Heos.Json (yesNo, trueFalse) where

import Data.Aeson.Types (Parser)
import Data.Text (Text)
import Data.Text qualified as T

-- | Read @"yes"@ as 'True' and @"no"@ as 'False'; anything else fails.
yesNo :: Text -> Parser Bool
yesNo txt = maybe (fail ("expected yes or no, got " <> T.unpack txt)) pure (go txt)
 where
  go = \case
    "yes" -> Just True
    "no" -> Just False
    _ -> Nothing

-- | Read @"true"@ as 'True' and @"false"@ as 'False'; anything else fails.
trueFalse :: Text -> Parser Bool
trueFalse txt = maybe (fail ("expected true or false, got " <> T.unpack txt)) pure (go txt)
 where
  go = \case
    "true" -> Just True
    "false" -> Just False
    _ -> Nothing
