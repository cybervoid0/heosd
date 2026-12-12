{-# LANGUAGE TemplateHaskell #-}

module Server (serve) where

import Heos
import Heos.Mcp
import MCP.Server
import MCP.Server.Derive
import Settings (AppSettings (..))

serve :: AppSettings -> IO ()
serve AppSettings{deviceParams, httpConfig, toolSettings} = withSupervised deviceParams $ \getDevice ->
  let handle = handleTool deviceParams.heos.logger toolSettings getDevice
   in runMcpServerHttpWithConfig
        httpConfig
        serverInfo
        noHandlers{tools = Just $(deriveToolHandlerWithDescription ''HeosTool 'handle descriptions)}