{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE StrictData            #-}

-- | How the command-line program starts the solvers: both are looked up on the PATH, unless the
-- folder of SDPB is given, and SDPB is started with MPI on one node.
module Launch
  ( highsCommand
  , SdpbLaunch (..)
  , sdpbCommand
  ) where

import Data.ByteString.Char8 qualified as ByteString
import Data.Maybe (fromMaybe)
import System.Directory.OsPath (doesFileExist, findExecutable, makeAbsolute)
import System.File.OsPath qualified as File
import System.OsPath (OsPath, (</>))

import ExactFR.Format.Problem (sha256Hex)
import ExactFR.Path (toPath)
import ExactFR.Spawn (Command (..), command)

-- | @highs@ on the PATH.
highsCommand :: Command
highsCommand = command (toPath "highs")

-- | How SDPB is started.
data SdpbLaunch = MkSdpbLaunch
  { -- | The folder that holds @sdpb@. Without one, it is looked up on the PATH.
    folder          :: Maybe OsPath
    -- | A file that @bash@ sources before it starts SDPB.
  , environmentFile :: Maybe OsPath
    -- | The number of MPI processes, of one thread each.
  , numProcesses    :: Int
  }
  deriving stock (Eq, Show)

-- | The command that starts SDPB.
--
-- All processes stay on this node: inside a step of a Slurm allocation of several nodes, Open MPI
-- would otherwise read the whole allocation from the environment and spread them over every node.
sdpbCommand :: SdpbLaunch -> IO Command
sdpbCommand launch = do
  -- SDPB is started in another folder
  environment <- traverse makeAbsolute launch.environmentFile
  found <- maybe (findExecutable name) (pure . Just . (</> name)) launch.folder
  -- not found on this PATH, it can still be on the one that the environment file sets
  sdpbFile <- maybe (pure name) makeAbsolute found
  isThere <- doesFileExist sdpbFile
  hash <- if isThere then ByteString.unpack . sha256Hex <$> File.readFile' sdpbFile else pure "?"
  let ranks = show (max 1 launch.numProcesses)
  pure (command (toPath "bash"))
    { arguments =
        [ toPath "-c", toPath script, toPath ("sdpb-sha256:" <> take 16 hash)
        , fromMaybe mempty environment, toPath ranks, sdpbFile ] }
  where
    name = toPath "sdpb"
    -- $0: only a name, which says in the certificates which sdpb ran; $1: the environment
    -- file, or nothing; $2: the number of ranks; $3: sdpb; then SDPB's arguments
    script = unwords
      [ "environment=$1 ranks=$2 sdpb=$3; shift 3;"
      , "if [ -n \"$environment\" ]; then source \"$environment\" || exit; fi;"
      , "if ! command -v \"$sdpb\" > /dev/null; then echo \"sdpb not found: $sdpb\"; exit 127; fi;"
      , "ulimit -c 0;"
      , "for v in $(compgen -e | grep -E '^(SLURM_|SLURMD_|PMIX_|PMI_)'); do unset \"$v\"; done;"
      , "export OMPI_MCA_ras=^slurm OMPI_MCA_plm=^slurm OMPI_MCA_rmaps_base_oversubscribe=1"
      , "PRTE_MCA_rmaps_default_mapping_policy=:oversubscribe OMPI_MCA_osc=^ucx OMP_NUM_THREADS=1;"
      , "exec mpirun --oversubscribe --host \"$(hostname):$ranks\" -np \"$ranks\""
      , "\"$sdpb\" \"$@\"" ]
