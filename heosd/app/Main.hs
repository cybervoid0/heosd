module Main (main) where

import Data.Functor ((<&>))
import Server (ServeMode (..), serve)
import Settings (loadSettings)
import System.Environment (getArgs)
import System.IO (BufferMode (LineBuffering), hSetBuffering, hSetEncoding, stdin, stdout, utf8)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetEncoding stdin utf8
  serveMode <-
    getArgs <&> \case
      ["stdio"] -> Stdio
      _ -> Http
  loadSettings >>= serve serveMode
