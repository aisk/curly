{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StaticPointers #-}
-- Pre-build rules that translate the curly modules of a component.  For
-- every module in `autogen-modules` that exists as `Foo.curly` in one of the
-- hs-source-dirs there is a rule
--
-- > <source dir>/Foo.curly  ->  <autogen directory of the component>/Foo.hs
--
-- `curly` is looked up on the PATH when the package is built.  The file
-- needs Cabal, Cabal-hooks, directory, filepath and process (see
-- `setup-depends` in the cabal file) and can be copied as it is.
module SetupHooks (setupHooks) where

import Control.Monad (filterM, forM_)
import Control.Monad.IO.Class (liftIO)
import qualified Data.List.NonEmpty as NE
import Data.String (fromString)
import qualified Distribution.ModuleName as ModuleName
import Distribution.Simple.LocalBuildInfo (mbWorkDirLBI, withPrograms)
import Distribution.Simple.Program (programPath, requireProgram)
import Distribution.Simple.SetupHooks
import Distribution.Types.Component (componentBuildInfo)
import Distribution.Utils.Path
import Distribution.Verbosity (normal)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (takeDirectory)
import System.Process (callProcess)

-- | Options for every run of curly, for example @["--lint=error"]@ or
-- @["--positions=header"]@ (what `-optF` passes to the preprocessor).
curlyOptions :: [String]
curlyOptions = []

setupHooks :: SetupHooks
setupHooks = noSetupHooks
  { buildHooks = noBuildHooks { preBuildComponentRules = Just (rules (static ()) curlyRules) } }

curlyRules :: PreBuildComponentInputs -> RulesM ()
curlyRules (PreBuildComponentInputs _ lbi target) = do
  let info = componentBuildInfo (targetComponent target)
      outDir = autogenComponentModulesDir lbi (targetCLBI target)
      -- symbolic paths are relative to the package; this makes real ones
      real = interpretSymbolicPath (mbWorkDirLBI lbi)
  (curly, _) <- liftIO (requireProgram normal (simpleProgram "curly") (withPrograms lbi))
  forM_ (autogenModules info) $ \m -> do
    let name = ModuleName.toFilePath m
        source = makeRelativePathEx (name ++ ".curly") :: RelativePath Source File
        output = makeRelativePathEx (name ++ ".hs") :: RelativePath Source File
    found <- liftIO (filterM (\dir -> doesFileExist (real (dir </> source))) (hsSourceDirs info))
    case found of
      -- an autogen module that is not curly's, Paths_<package> for one
      [] -> pure ()
      dir : _ ->
        registerRule_ (fromString ("curly:" ++ name)) $
          staticRule
            (mkCommand (static Dict) (static runCurly)
              ( programPath curly
              , curlyOptions
              , getSymbolicPath (dir </> source)
              , real (dir </> source)
              , real (outDir </> output) ))
            [FileDependency (Location dir source)]
            (Location outDir output NE.:| [])

-- | The call GHC makes for a `-pgmF` preprocessor: the name for the LINE
-- pragmas (relative to the package, where GHC runs), the input, the output.
runCurly :: (FilePath, [String], FilePath, FilePath, FilePath) -> IO ()
runCurly (curly, options, name, input, output) = do
  createDirectoryIfMissing True (takeDirectory output)
  callProcess curly ([name, input, output] ++ options)
