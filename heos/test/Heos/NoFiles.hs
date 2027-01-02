{-# LANGUAGE CPP #-}

-- | Running out of file descriptors on purpose. A module of its own, because
--   only Unix can do it, and the other tests run on Windows as well.
module Heos.NoFiles (withoutFiles) where

#if defined(mingw32_HOST_OS)
withoutFiles :: Maybe (IO () -> IO ())
withoutFiles = Nothing
#else
import Control.Exception (bracket, finally)
import Network.Socket (Family (AF_INET), SocketType (Stream), close, defaultProtocol, socket, unsafeFdSocket)
import System.Posix.Resource (Resource (ResourceOpenFiles), ResourceLimit (..), ResourceLimits (..), getResourceLimit, setResourceLimit)

-- | Run an action while the program can open nothing new; what is open goes
--   on working. 'Nothing' where the system has no such limit.
--
--   The limit is the first free number. Not 0: then poll fails too, GHC's
--   timers stop with it, and the test hangs.
withoutFiles :: Maybe (IO () -> IO ())
withoutFiles = Just $ \act -> do
  limits <- getResourceLimit ResourceOpenFiles
  free <- bracket (socket AF_INET Stream defaultProtocol) close unsafeFdSocket
  (setResourceLimit ResourceOpenFiles limits{softLimit = ResourceLimit (fromIntegral free)} >> act)
    `finally` setResourceLimit ResourceOpenFiles limits
#endif
