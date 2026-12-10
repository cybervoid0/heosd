module Heos.ToParam (ToParam (..), (.=), (.=?), fromParam) where

import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Heos.Url (UrlPair, makePair)

-- | How a value looks on the wire. Only the value: the key is added by (.=).
class ToParam a where
  toParam :: a -> Text

instance ToParam Text where
  toParam = id
instance ToParam Int where
  toParam = T.pack . show

-- | Lists go comma-separated: qid=4,5,6, pid=3,1,4
instance (ToParam a) => ToParam [a] where
  toParam = T.intercalate "," . map toParam

-- | A parameter: key and value.
(.=) :: (ToParam a) => Text -> a -> UrlPair
k .= v = makePair k (toParam v)

-- | An optional parameter: Nothing leaves it out of the command entirely.
(.=?) :: (ToParam a) => Text -> Maybe a -> [UrlPair]
k .=? v = maybe [] (\x -> [k .= x]) v

-- | Обратное к 'toParam': принимает текст с провода и возвращает значение,
--   которое так записывается. Перебирает все значения типа от minBound до
--   maxBound: "pause" даёт Just Pause, "off" даёт Just Off, "abc" даёт Nothing.
fromParam :: (ToParam a, Bounded a, Enum a) => Text -> Maybe a
fromParam t = find ((== t) . toParam) [minBound .. maxBound]