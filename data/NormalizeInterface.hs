-- | Zeroes the source hash and the interface hash in a GHC interface
-- file. Importing modules don't read either, so the rewritten file stays
-- the same across edits that leave the compiled module the same.
--
-- Usage: normalize-interface LIBDIR (static|dynamic) INPUT OUTPUT
module Main (main) where

import GHC
import GHC.Driver.Env (hsc_NC)
import GHC.Driver.Session (targetProfile, targetWays_)
import GHC.Fingerprint (fingerprint0)
import GHC.Iface.Binary (CheckHiWay (IgnoreHiWay), TraceBinIFace (QuietBinIFace), readBinIface, writeBinIface)
import GHC.Platform.Ways (Way (WayDyn), addWay)
import GHC.Unit.Module.ModIface (ModIfaceBackend (..), ModIface_ (..))
import Control.Monad.IO.Class (liftIO)
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    [libdir, way, input, output] -> runGhc (Just libdir) $ do
      sessionFlags <- getSessionDynFlags
      session <- getSession
      let flags = case way of
            "dynamic" -> sessionFlags{targetWays_ = addWay WayDyn (targetWays_ sessionFlags)}
            _ -> sessionFlags
          profile = targetProfile flags
      liftIO $ do
        interface <- readBinIface profile (hsc_NC session) IgnoreHiWay QuietBinIFace input
        writeBinIface profile QuietBinIFace output interface
          { mi_src_hash = fingerprint0
          , mi_final_exts = (mi_final_exts interface){mi_iface_hash = fingerprint0}
          }
    _ -> die "usage: normalize-interface LIBDIR (static|dynamic) INPUT OUTPUT"
