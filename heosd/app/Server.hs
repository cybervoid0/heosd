{-# LANGUAGE TemplateHaskell #-}

module Server (serve, ServeMode (..)) where

import Control.Concurrent (MVar, newEmptyMVar, newMVar, takeMVar, tryPutMVar)
import Control.Concurrent.Async (race_)
import Control.Exception (finally)
import Control.Monad (forM_, void)
import Heos
import Heosd.Mcp
import MCP.Server
import MCP.Server.Derive
import Settings (AppSettings (..))
import System.Posix.Signals (Handler (Catch), installHandler, sigINT, sigTERM)

-- | How the agent talks to the daemon: Stdio when the client starts it
--   itself, Http when it already runs and listens on a port.
data ServeMode = Stdio | Http

serve :: ServeMode -> AppSettings -> IO ()
serve mode AppSettings{deviceParams, httpConfig, toolSettings} = do
  timer <- newMVar Nothing
  told <- toldToEnd
  withSupervised deviceParams $ \getDevice ->
    let settings = toolSettings{timerEndsWithClient = case mode of Stdio -> True; Http -> False}
        handle = handleTool deviceParams.heos.logger settings getDevice timer
        handlers = noHandlers{tools = Just $(deriveToolHandlerWithDescription ''HeosTool 'handle descriptions)}
        run = case mode of
          Stdio -> runMcpServerStdio serverInfo handlers
          Http -> runMcpServerHttpWithConfig httpConfig serverInfo handlers
     in -- Ending in the middle of a fade must not leave the volume low.
        -- The connection is open until this returns, so there is a way to
        -- put it back.
        race_ (takeMVar told) run `finally` stopTimer timer

-- | Filled when the program is told to end: Ctrl-C, or the SIGTERM of a
--   client or of systemd. Left to itself, SIGTERM ends it on the spot.
--
--   A repeated signal changes nothing: after npx, one Ctrl-C arrives twice,
--   from the terminal and from the launcher. SIGHUP is left alone: under
--   nohup it is ignored, and a handler here would undo that.
toldToEnd :: IO (MVar ())
toldToEnd = do
  told <- newEmptyMVar
  forM_ [sigINT, sigTERM] $ \signal -> installHandler signal (Catch (void (tryPutMVar told ()))) Nothing
  pure told
