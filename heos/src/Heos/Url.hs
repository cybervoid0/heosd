-- |
-- Module      : Heos.Url
-- Description : The text form of commands and replies
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- A HEOS command is a line such as
-- @heos:\/\/player\/set_volume?pid=1&level=15@, and the @message@ field of a
-- reply is a query string of the same shape. This module writes and
-- reads both, with the escaping the protocol asks for.
module Heos.Url (
  -- * Parameters
  ParamKey,
  KeyFailure (..),
  UrlPair (..),
  UrlParam (..),
  UrlResponse (..),
  makeKey,
  makeParamKey,
  makePair,
  renderProblem,

  -- * Writing
  renderCommandUrl,
  renderQuery,
  renderUrlParams,
  renderValue,

  -- * Reading
  decodeCommandUrl,
  decodeQuery,
  decodeValue,
  splitPair,
  lookupFlag,
  lookupParam,
) where

import Control.Monad (unless, when)
import Data.Char (isAlphaNum)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | Why a text cannot be a parameter key.
data KeyFailure
  = -- | The key is empty.
    EmptyKey
  | -- | The key has characters other than letters, digits and @_@.
    IllegalKey Text
  deriving (Show, Eq)

-- | A 'KeyFailure' in words.
renderProblem :: KeyFailure -> Text
renderProblem EmptyKey = "Empty key"
renderProblem (IllegalKey key) = "Illegal symbols in key: " <> key

-- | A parameter key: not empty, only letters, digits and @_@. Made with
--   'makeParamKey' or 'makeKey'.
newtype ParamKey = ParamKey {text :: Text}
  deriving stock (Show)
  deriving newtype (Eq)

-- | Check a text and make a key of it.
makeParamKey :: Text -> Either KeyFailure ParamKey
makeParamKey txt = do
  when (T.null txt) $ Left EmptyKey
  unless (T.all (\c -> isAlphaNum c || c == '_') txt) $ Left (IllegalKey txt)
  pure $ ParamKey txt

-- | A key from a literal in the source code. Calls 'error' on a text
--   that is not a valid key.
makeKey :: Text -> ParamKey
makeKey k = either (error . T.unpack . renderProblem) id (makeParamKey k)

-- | A key and its value. The value is plain text: a list such as
--   @4,5,6@ is a value with commas in it.
data UrlPair = UrlPair {key :: ParamKey, val :: Text} deriving (Show, Eq)

-- | A pair from a key literal and a value. Calls 'error' on an invalid
--   key, like 'makeKey'.
makePair :: Text -> Text -> UrlPair
makePair key = UrlPair (makeKey key)

joinPair :: UrlPair -> Text
joinPair (UrlPair key val) = key.text <> "=" <> renderValue val

-- | One piece of a query string, as read from the device.
data UrlParam
  = -- | A bare word without @=@, such as @command under process@.
    UrlFlag Text
  | -- | A key with its value.
    UrlKeyValue UrlPair
  | -- | A piece whose key is not valid: the piece as received, and why.
    UrlFailure Text KeyFailure
  deriving (Show, Eq)

-- | The value of the first parameter with this key.
lookupParam :: Text -> [UrlParam] -> Maybe Text
lookupParam k ps = listToMaybe [p.val | UrlKeyValue p <- ps, p.key.text == k]

-- | Whether this bare word is among the parameters.
lookupFlag :: Text -> [UrlParam] -> Bool
lookupFlag flag = elem (UrlFlag flag)

-- | A command line taken apart: what stands before @?@, and the
--   parameters after it.
data UrlResponse = UrlResponse {address :: Text, params :: [UrlParam]} deriving (Show, Eq)

-- | A command line from its address and parameters. Values are escaped.
--
-- > renderCommandUrl "heos://player/get_volume" ["pid" .= PlayerId 1]
-- >   == "heos://player/get_volume?pid=1"
renderCommandUrl :: Text -> [UrlPair] -> Text
renderCommandUrl address [] = address
renderCommandUrl address pairs = address <> "?" <> renderQuery pairs

-- | A query string from pairs: @key1=val1&key2=val2@. Values are escaped.
renderQuery :: [UrlPair] -> Text
renderQuery pairs = T.intercalate "&" (joinPair <$> pairs)

-- | A query string from parameters of any kind, the reverse of
--   'decodeQuery'.
renderUrlParams :: [UrlParam] -> Text
renderUrlParams params = T.intercalate "&" (go <$> params)
 where
  go (UrlFlag flag) = flag
  go (UrlKeyValue p) = joinPair p
  go (UrlFailure txt _) = txt

-- | Escape a value: @&@, @=@ and @%@ become @%26@, @%3D@ and @%25@; a
--   line break becomes a space.
renderValue :: Text -> Text
renderValue = T.concatMap replace
 where
  replace = \case
    '&' -> "%26"
    '%' -> "%25"
    '=' -> "%3D"
    '\r' -> " "
    '\n' -> " "
    c -> T.singleton c

-- | Split a command line into its address and its parameters.
decodeCommandUrl :: Text -> UrlResponse
decodeCommandUrl txt = case query of
  "" -> UrlResponse address []
  q -> UrlResponse address (decodeQuery $ T.drop 1 q)
 where
  (address, query) = T.breakOn "?" txt

-- | Split a query string into parameters. Empty pieces are dropped.
--
-- > decodeQuery "pid=1&level=15"
decodeQuery :: Text -> [UrlParam]
decodeQuery = map splitPair . filter (not . T.null) . T.splitOn "&"

-- | Read one piece of a query string: a flag when it has no @=@, a
--   'UrlFailure' when its key is not valid.
splitPair :: Text -> UrlParam
splitPair txt = case T.breakOn "=" txt of
  (key, "") -> UrlFlag key
  (key, val) -> case makeParamKey key of
    Left failure -> UrlFailure txt failure
    Right validKey -> UrlKeyValue $ UrlPair validKey (decodeValue $ T.drop 1 val)

-- | Undo the escaping of 'renderValue': @%26@, @%3D@ and @%25@ become
--   @&@, @=@ and @%@.
decodeValue :: Text -> Text
decodeValue = T.pack . go . T.unpack
 where
  go = \case
    ('%' : '2' : '6' : rest) -> '&' : go rest
    ('%' : '3' : 'D' : rest) -> '=' : go rest
    ('%' : '2' : '5' : rest) -> '%' : go rest
    (c : rest) -> c : go rest
    [] -> []
