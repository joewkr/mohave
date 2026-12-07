{-# LANGUAGE CPP #-}
{-# LANGUAGE DisambiguateRecordFields #-}
module SetupHooks (setupHooks) where

import           Data.Char (isDigit, toUpper)
import           Data.List (nub)
import           Distribution.Simple.Program (configureProgram, defaultProgramDb, getDbProgramOutput, pkgConfigProgram)
import           Distribution.Simple.SetupHooks hiding (ComponentDiff(..))
import           Distribution.Types.PackageDescription (allBuildInfo)
import           Distribution.Types.PkgconfigDependency (PkgconfigDependency(..))
import           Distribution.Types.PkgconfigName (unPkgconfigName)
import qualified Distribution.Types.LocalBuildConfig as LBC
import qualified Distribution.Verbosity as V

setupHooks :: SetupHooks
setupHooks = noSetupHooks{
  configureHooks=noConfigureHooks{preConfComponentHook=Just addPkgConfigVersionDefs}}

-- Defines CPP macros with the versions of all pkg-config modules the package
-- depends on. The package description is already finalized at this point, so
-- only dependencies enabled under the configured flags are taken into account.
-- The macros are added to every component, as components (e.g. test suites) may
-- use them without listing the modules in their own `pkgconfig-depends`.
addPkgConfigVersionDefs :: PreConfComponentHook
addPkgConfigVersionDefs inputs@PreConfComponentInputs{packageBuildDescr=descr} = do
  let
    comp = component inputs
    modules = nub
      [ unPkgconfigName name
      | bi <- allBuildInfo $ LBC.localPkgDescr descr
      , PkgconfigDependency name _ <- pkgconfigDepends bi]
  versionDefs <- mapM pkgConfigVersion modules
  let cppOpts = "-DPKG_VERSION(a,b,c)=(a*65025 + b*255 + c)" : versionDefs
  return (noPreConfComponentOutputs inputs)
    {componentDiff=buildInfoComponentDiff (componentName comp) emptyBuildInfo{cppOptions=cppOpts}}

pkgConfigVersion :: String -> IO String
pkgConfigVersion moduleName = do
  pkgDb <- configureProgram verbosity pkgConfigProgram defaultProgramDb
  pkgConfigOutput <- getDbProgramOutput verbosity pkgConfigProgram pkgDb ["--modversion", moduleName]
  let versionNumber =  combineMMP . getMMP . takeWhile (\c -> isDigit c || c == '.') $ init pkgConfigOutput
  return $! "-DPKG_CONFIG_" ++ (map toUpper moduleName) ++ "_VERSION=" ++ (show versionNumber)
  where
    verbosity =
#if MIN_VERSION_Cabal(3,17,0)
      V.mkVerbosity V.defaultVerbosityHandles $
#endif
      V.normal

-- Parse a version string assuming the Major.Minor.Patch format
getMMP :: String -> (Int, Int, Int)
getMMP version = (read major, read minor, read path)
  where
    (major, minorPath) = span (/= '.') version
    (minor, couldBePath) = if null minorPath
      then ("0", "")
      else span (/= '.') (drop 1 minorPath)
    path = if null couldBePath then "0" else (fst . span (/= '.') $ drop 1 couldBePath)

combineMMP :: (Int, Int, Int) -> Int
combineMMP (major, minor, path) = major*255^2 + minor*255 + path
