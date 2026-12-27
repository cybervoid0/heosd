{-# LANGUAGE TemplateHaskell #-}

module Server (serve) where

import Control.Concurrent (newMVar)
import Heos
import Heosd.Mcp
import MCP.Server
import MCP.Server.Derive
import Settings (AppSettings (..))

serve :: AppSettings -> IO ()
serve AppSettings{deviceParams, httpConfig, toolSettings} = do
  timer <- newMVar Nothing
  withSupervised deviceParams $ \getDevice ->
    let handle = handleTool deviceParams.heos.logger toolSettings getDevice timer
     in runMcpServerHttpWithConfig
          httpConfig
          serverInfo
          noHandlers{tools = Just $(deriveToolHandlerWithDescription ''HeosTool 'handle descriptions)}
