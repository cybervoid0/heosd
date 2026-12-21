-- |
-- Module      : Heos.ToParam
-- Description : Values as command parameters
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- How Haskell values are written into a command, and read back from a
-- reply.
module Heos.ToParam (ToParam (..), (.=), (.=?), fromParam) where

import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Heos.Url (UrlPair, makePair)

-- | Values that can be the value of a command parameter.
class ToParam a where
  -- | The value as it is written in a command, before escaping.
  toParam :: a -> Text

instance ToParam Text where
  toParam = id

instance ToParam Int where
  toParam = T.pack . show

-- | Lists are written comma-separated: @4,5,6@.
instance (ToParam a) => ToParam [a] where
  toParam = T.intercalate "," . map toParam

-- | A parameter: a key and its value.
--
-- > "level" .= (15 :: Int)
(.=) :: (ToParam a) => Text -> a -> UrlPair
k .= v = makePair k (toParam v)

-- | An optional parameter: 'Nothing' leaves it out of the command.
(.=?) :: (ToParam a) => Text -> Maybe a -> [UrlPair]
k .=? v = maybe [] (\x -> [k .= x]) v

-- | The inverse of 'toParam': the value that is written this way, if
--   there is one.
--
-- > fromParam "pause" == Just Pause
-- > fromParam "abc"   == (Nothing :: Maybe PlayState)
fromParam :: (ToParam a, Bounded a, Enum a) => Text -> Maybe a
fromParam t = find ((== t) . toParam) [minBound .. maxBound]
