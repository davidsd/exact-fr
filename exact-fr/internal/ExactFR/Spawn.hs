{-# LANGUAGE CApiFFI               #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}

-- | Start the solvers (HiGHS, SDPB) without copying this process: a @fork@ of a process with a
-- heap of tens of GB can be refused for lack of memory although the solver needs almost none.
-- See cbits/efr_spawn.cpp.
module ExactFR.Spawn
  ( Command (..)
  , command
  , commandString
  , runLogged
  ) where

import Control.Concurrent.Async (wait, withAsync)
import Control.Exception (mask, onException)
import Control.Monad (when)
import Data.ByteString.Short qualified as ShortByteString
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Foreign (Ptr, alloca, nullPtr, peek, withArray0)
import Foreign.C (CInt (..), CString, Errno (..), errnoToIOError)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.OsPath (OsPath)
import System.OsPath qualified as OsPath
import System.OsString (OsString)
import System.OsString.Internal.Types (OsString (..), PosixString (..))

import ExactFR.Path (pathString, toPath)

foreign import ccall safe "efr_spawn" c_spawn
  :: CString -> Ptr CString -> Ptr CString -> Ptr CInt -> IO CInt
foreign import ccall safe "efr_wait" c_wait :: CInt -> IO ()
foreign import ccall safe "efr_stop" c_stop :: CInt -> IO ()
foreign import ccall safe "efr_reap" c_reap :: CInt -> IO CInt

-- | How to start a program. The arguments that depend on the problem are added after these.
data Command = MkCommand
  { -- | An absolute path, or a name to look up on the PATH.
    executable           :: OsPath
    -- | The first arguments. To start @sdpb@ with @mpirun@, the executable is @mpirun@, and
    -- these are the number of processes and the path of @sdpb@.
  , arguments            :: [OsString]
    -- | Set for the program on top of the environment of this process.
  , environmentVariables :: Map OsString OsString
  }
  deriving stock (Eq, Show)

-- | A program with no arguments or environment variables of its own.
command :: OsPath -> Command
command path = MkCommand { executable = path, arguments = [], environmentVariables = Map.empty }

-- | The command as text, for messages and certificates.
commandString :: Command -> String
commandString c = unwords (map pathString (c.executable : c.arguments))

-- | @runLogged dir command args log@: run the command with further arguments in the folder
-- @dir@, with its output and errors in the file @log@ (relative to this process's folder, as
-- @dir@ is). A program ended by signal n gives @ExitFailure (-n)@, and one that is not found
-- @ExitFailure 127@.
--
-- An asynchronous exception in this thread (from @timeout@, say) stops the command: it and the
-- processes that it started get SIGTERM, and those that are left when it has ended, or after 10
-- seconds, SIGKILL. The exception goes on when the command has ended.
runLogged :: OsPath -> Command -> [OsString] -> OsPath -> IO ExitCode
runLogged dir c args logFile = do
  inherited <- mapM encodeVariable =<< getEnvironment
  let environment = Map.union c.environmentVariables (Map.fromList inherited)
      -- glibc before 2.29 has no "change folder" action: a shell does it and becomes the program
      argv = map toPath ["/bin/sh", "-c", "cd \"$1\" && shift && exec \"$@\"", "sh"]
             ++ [dir, c.executable] ++ c.arguments ++ args
      assignments = [ name <> toPath "=" <> value | (name, value) <- Map.toList environment ]
  withOsString logFile $ \clog -> withOsStrings argv $ \cargv ->
   withOsStrings assignments $ \cenv -> alloca $ \cpid -> do
    -- only the wait can be interrupted: the call to the system that waits runs in a thread of
    -- its own, which ends once the command has ended or was stopped
    r <- mask $ \restore -> do
      pid <- spawn clog cargv cenv cpid
      withAsync (c_wait pid) (\ended -> restore (wait ended) `onException` c_stop pid)
        `onException` c_reap pid
      c_reap pid
    pure (if r == 0 then ExitSuccess else ExitFailure (fromIntegral r))
  where
    spawn clog cargv cenv cpid = do
      e <- c_spawn clog cargv cenv cpid
      when (e /= 0) $
        ioError (errnoToIOError ("starting " ++ commandString c) (Errno e) Nothing Nothing)
      peek cpid
    encodeVariable (name, value) = (,) <$> OsPath.encodeFS name <*> OsPath.encodeFS value

withOsString :: OsString -> (CString -> IO a) -> IO a
withOsString (OsString (PosixString bytes)) = ShortByteString.useAsCString bytes

-- | The strings as a C array that ends in a null pointer.
withOsStrings :: [OsString] -> (Ptr CString -> IO a) -> IO a
withOsStrings strings go = collect [] strings
  where
    collect pointers []         = withArray0 nullPtr (reverse pointers) go
    collect pointers (s : rest) = withOsString s (\pointer -> collect (pointer : pointers) rest)
