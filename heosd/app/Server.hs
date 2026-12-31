{-# LANGUAGE TemplateHaskell #-}

module Server (serve, ServeMode (..)) where

import Control.Concurrent (newMVar)
import Heos
import Heosd.Mcp
import MCP.Server
import MCP.Server.Derive
import Settings (AppSettings (..))

-- | How the agent talks to the daemon: Stdio when the client starts it
--   itself, Http when it already runs and listens on a port.
data ServeMode = Stdio | Http

serve :: ServeMode -> AppSettings -> IO ()
serve mode AppSettings{deviceParams, httpConfig, toolSettings} = do
  timer <- newMVar Nothing
  withSupervised deviceParams $ \getDevice ->
    let handle = handleTool deviceParams.heos.logger toolSettings getDevice timer
        handlers = noHandlers{tools = Just $(deriveToolHandlerWithDescription ''HeosTool 'handle descriptions)}
     in case mode of
          -- The client may close at night with a sleep timer still running:
          -- the music would then play till morning.
          Stdio -> runMcpServerStdio serverInfo handlers >> waitForTimer timer
          Http ->
            runMcpServerHttpWithConfig
              httpConfig
              serverInfo
              handlers
