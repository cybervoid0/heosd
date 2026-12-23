-- |
-- Module      : Heos.Connection.Framing
-- Description : Cutting a byte stream into lines
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- A socket gives bytes in pieces of any size; the protocols speak in
-- lines. This module puts the lines back together.
module Heos.Connection.Framing (
  splitLines,
  Pending (..),
  emptyPending,
  feedChunk,
  readLines,
) where

import Control.Monad (forM_, when)
import Data.Bifunctor (Bifunctor (first))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Void (Void)
import Heos.Error (ConnectionError (ConnectionLost, LineTooLong))
import Network.Socket (Socket)
import Network.Socket.ByteString (recv)
import UnliftIO (MonadIO (liftIO), throwIO)

-- | Split bytes into the complete lines and the unfinished rest. Takes
--   the bytes, then the line ending; the ending is dropped from the
--   lines.
--
-- > splitLines "one\r\ntwo\r\nthr" "\r\n" == (["one", "two"], "thr")
splitLines :: ByteString -> ByteString -> ([ByteString], ByteString)
splitLines bs lineEnd
  | BS.null after = ([], line)
  | otherwise = first (line :) (splitLines next lineEnd)
 where
  (line, after) = BS.breakSubstring lineEnd bs
  next = BS.drop (BS.length lineEnd) after

-- | The line that has not ended yet.
data Pending = Pending
  { chunks :: [ByteString]
  -- ^ Its pieces as they arrived, newest first.
  , size :: Int
  -- ^ Their total length in bytes.
  }
  deriving (Show, Eq)

-- | No unfinished line.
emptyPending :: Pending
emptyPending = Pending [] 0

-- | Add newly received bytes to the unfinished line: the lines they
--   complete, in order, and what is still unfinished. Takes the line
--   ending, the unfinished line, and the new bytes.
feedChunk :: ByteString -> Pending -> ByteString -> ([ByteString], Pending)
feedChunk lineEnd pending chunk
  | BS.null chunk = ([], pending)
  | lineEnd `BS.isInfixOf` joint = (complete, fromRest rest)
  | otherwise = ([], Pending (chunk : pending.chunks) (pending.size + BS.length chunk))
 where
  joint = case pending.chunks of
    c : _ -> BS.takeEnd 1 c <> chunk
    [] -> chunk
  (complete, rest) = splitLines (BS.concat (reverse (chunk : pending.chunks))) lineEnd
  fromRest r
    | BS.null r = emptyPending
    | otherwise = Pending [BS.copy r] (BS.length r)

-- | Read a socket forever and hand every complete line to the given
--   action. Takes the line ending, how many bytes to read at a time,
--   the longest line allowed, the socket, and the action.
--
--   Throws 'ConnectionLost' when the other side closes the socket, and
--   'LineTooLong' when a line grows past the limit.
readLines :: (MonadIO m) => ByteString -> Int -> Int -> Socket -> (ByteString -> m ()) -> m Void
readLines lineEnd chunkLength maxLineLen sock route = go emptyPending
 where
  go pending = do
    chunk <- liftIO $ recv sock chunkLength
    when (BS.null chunk) $ throwIO ConnectionLost
    let (complete, pending') = feedChunk lineEnd pending chunk
    forM_ complete $ \line -> do
      when (BS.length line > maxLineLen) $
        throwIO LineTooLong
      route line
    when (pending'.size > (maxLineLen + BS.length lineEnd - 1)) $ throwIO LineTooLong
    go pending'
