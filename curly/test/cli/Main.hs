-- |
-- Tests of the command line tool that do not need GHC: @curly build@
-- (manifest, incremental writes, stale files, @--check@, the position
-- switches, @--watch@), the @-pgmF@ entry point, @curly check@,
-- the lint options of all three, the project file @curly.toml@, @curly diag@
-- on build output that is given to it, @curly fmt@, and @curly migrate@.
--
-- The tool is run as a process; cabal puts it on the PATH
-- (@build-tool-depends@).
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (when)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, nub, sort)
import System.Directory
import System.Exit (ExitCode (..))
import System.FilePath
import System.IO (Handle, IOMode (..), hClose, hGetLine, openFile)
import System.Process
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

import Timed

workDir :: FilePath
workDir = ".." </> "dist-newstyle" </> "curly-cli-tests"

-- | A fresh package directory with the given files.
package :: String -> [(FilePath, String)] -> IO FilePath
package name files = do
  let dir = workDir </> name
  exists <- doesDirectoryExist dir
  when exists (removeDirectoryRecursive dir)
  createDirectoryIfMissing True dir
  mapM_ (\(f, content) -> write (dir </> f) content) files
  pure dir

write :: FilePath -> String -> IO ()
write f content = createDirectoryIfMissing True (takeDirectory f) >> writeFile f content

curly :: FilePath -> [String] -> IO (ExitCode, String, String)
curly dir args = runTimed 60 (proc "curly" args) { cwd = Just dir } ""

succeeds :: FilePath -> [String] -> IO String
succeeds dir args = do
  (code, out, err) <- curly dir args
  assertEqual ("curly " ++ unwords args ++ ":\n" ++ out ++ err) ExitSuccess code
  pure (out ++ err)

fails :: Int -> FilePath -> [String] -> IO String
fails n dir args = do
  (code, out, err) <- curly dir args
  assertEqual ("curly " ++ unwords args ++ ":\n" ++ out ++ err) (ExitFailure n) code
  pure (out ++ err)

moduleA, moduleB, broken :: String
moduleA = "module A\n\nexport fn a(x: Int): Int = x + 1\n"
moduleB = "module Sub.B\n\nimport A\n\nexport let b: Int = a(1)\n"
broken = "module A\n\nexport fn a(x: Int): Int = (x + \n"

-- The line that makes curly the preprocessor of a `.hs` file, and a file
-- that is Haskell.
preprocessorLine, haskell :: String
preprocessorLine = "{-# OPTIONS_GHC -F -pgmF curly #-}\n"
haskell = "module Plain where\n\nplain :: Int -> Int\nplain x = x + 1\n"

twoModules :: [(FilePath, String)]
twoModules = [("src/A.curly", moduleA), ("src/Sub/B.curly", moduleB)]

-- A string literal, whose type depends on the project file.
textModule :: String
textModule = "module A\n\nexport let name: String = \"x\"\n"

-- A warning of the lint (L23), and an error of the lint (L3).
withWarning, withLintError :: String
withWarning = "module A\n\nexport fn a(x: Int): Int { return x + 1 }\n"
withLintError = "module A\n\nexport fn a(l: [Int]): Int = match (l) { (x : xs) -> 1; _ -> 0 }\n"

-- | Put a file in place in one step, the way an editor that writes a
-- temporary file and renames it does: a watcher never sees half of it.
writeAtOnce :: FilePath -> FilePath -> String -> IO ()
writeAtOnce dir f content = do
  write (dir </> "incoming.tmp") content
  createDirectoryIfMissing True (takeDirectory (dir </> f))
  renameFile (dir </> "incoming.tmp") (dir </> f)

-- | Run @curly build --watch@ in a package; the action gets the process and
-- a way to wait for the next line of its standard output that starts with
-- the given text (half a minute at most).  Standard error goes to the file
-- @stderr.txt@ of the package.  The whole action has two minutes; the
-- watcher is killed when it ends, however it ends.
watching :: FilePath -> [String] -> (ProcessHandle -> (String -> IO String) -> IO a) -> IO a
watching dir args body = do
  errFile <- openFile (dir </> "stderr.txt") WriteMode
  bracket
    (createProcess (proc "curly" (["build", "--watch"] ++ args))
       { cwd = Just dir, std_out = CreatePipe, std_err = UseHandle errFile, std_in = NoStream, create_group = True })
    (\(_, _, _, ph) -> killGroup ph >> waitForProcess ph >> hClose errFile)
    (\(_, out, _, ph) -> case out of
        Just h -> timeout 120000000 (body ph (awaitLine h))
                    >>= maybe (assertFailure "curly build --watch: the test did not finish within 120 seconds") pure
        Nothing -> assertFailure "no pipe")

awaitLine :: Handle -> String -> IO String
awaitLine = awaitLineWithin 30

awaitLineWithin :: Int -> Handle -> String -> IO String
awaitLineWithin seconds h prefix = do
  r <- timeout (seconds * 1000000) go
  case r of
    Just l -> pure l
    Nothing -> assertFailure ("no line starting with " ++ show prefix ++ " within " ++ show seconds ++ " seconds")
  where
    go = do
      l <- hGetLine h
      if prefix `isPrefixOf` l then pure l else go

main :: IO ()
main = defaultMain $ testGroup "curly command line"
  [ testGroup "curly build"
      [ testCase "translates the tree and writes the manifest" $ do
          dir <- package "build-basic" twoModules
          out <- succeeds dir ["build"]
          assertBool out ("2 file(s) translated, 2 written" `isInfixOf` out)
          a <- readFile (dir </> "gen/A.hs")
          assertBool a ("{-# LINE 1 \"src/A.curly\" #-}\n" `isPrefixOf` a)
          b <- readFile (dir </> "gen/Sub/B.hs")
          assertBool b ("{-# LINE 1 \"src/Sub/B.curly\" #-}\n" `isPrefixOf` b)
          manifest <- lines <$> readFile (dir </> "gen/.curly-manifest")
          take 3 manifest @?= ["curly-manifest 1", "version\t0.1.0.0", "options\tline-path=relative line-target=source positions=full"]
          map (drop 2 . words) (drop 3 manifest) @?= [["A.hs", "src/A.curly"], ["Sub/B.hs", "src/Sub/B.curly"]]
      , testCase "the last line of a generated file records the hash of its source" $ do
          dir <- package "build-hash" twoModules
          _ <- succeeds dir ["build"]
          a <- lines <$> readFile (dir </> "gen/A.hs")
          manifest <- lines <$> readFile (dir </> "gen/.curly-manifest")
          let hash = head [h | ["file", h, "A.hs", _] <- map words manifest]
          last a @?= "-- curly-source-hash: " ++ hash
          length hash @?= 16
      , testCase "a second run writes nothing" $ do
          dir <- package "build-unchanged" twoModules
          _ <- succeeds dir ["build"]
          before <- mapM (getModificationTime . (dir </>)) ["gen/A.hs", "gen/Sub/B.hs", "gen/.curly-manifest"]
          out <- succeeds dir ["build"]
          assertBool out ("0 written, 2 unchanged" `isInfixOf` out)
          later <- mapM (getModificationTime . (dir </>)) ["gen/A.hs", "gen/Sub/B.hs", "gen/.curly-manifest"]
          later @?= before
      , testCase "only the changed file is rewritten" $ do
          dir <- package "build-changed" twoModules
          _ <- succeeds dir ["build"]
          bTime <- getModificationTime (dir </> "gen/Sub/B.hs")
          write (dir </> "src/A.curly") (moduleA ++ "\nlet unused: Int = 0\n")
          out <- succeeds dir ["build"]
          assertBool out ("1 written, 1 unchanged" `isInfixOf` out)
          bTime' <- getModificationTime (dir </> "gen/Sub/B.hs")
          bTime' @?= bTime
      , testCase "the output of a deleted or renamed source is removed, other files are not" $ do
          dir <- package "build-stale" twoModules
          _ <- succeeds dir ["build"]
          write (dir </> "gen/Sub/Handwritten.hs") "module Sub.Handwritten where\n"
          write (dir </> "gen/Other/Keep.txt") "not ours\n"
          renameFile (dir </> "src/Sub/B.curly") (dir </> "src/C.curly")
          out <- succeeds dir ["build"]
          assertBool out ("removed gen/Sub/B.hs" `isInfixOf` out)
          doesFileExist (dir </> "gen/Sub/B.hs") >>= assertBool "stale output still there" . not
          doesFileExist (dir </> "gen/C.hs") >>= assertBool "new output missing"
          doesFileExist (dir </> "gen/Sub/Handwritten.hs") >>= assertBool "a file curly did not write was removed"
          doesFileExist (dir </> "gen/Other/Keep.txt") >>= assertBool "a file curly did not write was removed"
          manifest <- readFile (dir </> "gen/.curly-manifest")
          assertBool manifest (not ("Sub/B.hs" `isInfixOf` manifest))
      , testCase "an emptied directory is removed with its last output" $ do
          dir <- package "build-stale-dir" twoModules
          _ <- succeeds dir ["build"]
          removeFile (dir </> "src/Sub/B.curly")
          _ <- succeeds dir ["build"]
          doesDirectoryExist (dir </> "gen/Sub") >>= assertBool "empty directory left behind" . not
      , testCase "--check: up to date, out of date, missing, stale" $ do
          dir <- package "build-check" twoModules
          missing <- fails 1 dir ["build", "--check"]
          assertBool missing ("gen/A.hs: missing" `isInfixOf` missing)
          doesDirectoryExist (dir </> "gen") >>= assertBool "--check wrote something" . not
          _ <- succeeds dir ["build"]
          _ <- succeeds dir ["build", "--check"]
          write (dir </> "src/A.curly") (moduleA ++ "\nlet more: Int = 0\n")
          stale <- fails 1 dir ["build", "--check"]
          assertBool stale ("gen/A.hs: out of date (source src/A.curly)" `isInfixOf` stale)
          assertBool stale (not ("Sub/B.hs" `isInfixOf` stale))
          _ <- succeeds dir ["build"]
          removeFile (dir </> "src/Sub/B.curly")
          gone <- fails 1 dir ["build", "--check"]
          assertBool gone ("gen/Sub/B.hs: stale" `isInfixOf` gone)
          doesFileExist (dir </> "gen/Sub/B.hs") >>= assertBool "--check removed a file"
      , testCase "--check notices an edited generated file" $ do
          dir <- package "build-check-edit" twoModules
          _ <- succeeds dir ["build"]
          appendFile (dir </> "gen/A.hs") "-- edited by hand\n"
          out <- fails 1 dir ["build", "--check"]
          assertBool out ("gen/A.hs: out of date" `isInfixOf` out)
      , testCase "a file with errors fails the build and keeps its previous output" $ do
          dir <- package "build-error" twoModules
          _ <- succeeds dir ["build"]
          old <- readFile (dir </> "gen/A.hs")
          length old `seq` write (dir </> "src/A.curly") broken
          out <- fails 1 dir ["build"]
          assertBool out ("src/A.curly:4:" `isInfixOf` out || "src/A.curly:3:" `isInfixOf` out)
          assertBool out ("1 failed" `isInfixOf` out)
          new <- readFile (dir </> "gen/A.hs")
          new @?= old
          manifest <- readFile (dir </> "gen/.curly-manifest")
          assertBool manifest ("A.hs" `isInfixOf` manifest)
      , testCase "--line-path=absolute" $ do
          dir <- package "build-absolute" twoModules
          _ <- succeeds dir ["build", "--line-path=absolute", "-o", "gen-abs"]
          absolute <- canonicalizePath (dir </> "src/A.curly")
          a <- readFile (dir </> "gen-abs/A.hs")
          takeWhile (/= '\n') a @?= "{-# LINE 1 \"" ++ absolute ++ "\" #-}"
      , testCase "--line-target=self names the generated file" $ do
          dir <- package "build-self" twoModules
          _ <- succeeds dir ["build", "--line-target=self", "--out-dir", "gen-hpc"]
          b <- readFile (dir </> "gen-hpc/Sub/B.hs")
          takeWhile (/= '\n') b @?= "{-# LINE 1 \"gen-hpc/Sub/B.hs\" #-}"
      , testCase "--positions=header writes one position pragma" $ do
          dir <- package "build-header" twoModules
          _ <- succeeds dir ["build", "--positions=header", "--check-output"]
          a <- readFile (dir </> "gen/A.hs")
          assertBool a (not ("COLUMN" `isInfixOf` a))
          length (filter ("{-# LINE" `isInfixOf`) (lines a)) @?= 1
          manifest <- readFile (dir </> "gen/.curly-manifest")
          assertBool manifest ("positions=header" `isInfixOf` manifest)
      , testCase "changing a position switch rewrites the files" $ do
          dir <- package "build-switch" twoModules
          _ <- succeeds dir ["build"]
          out <- succeeds dir ["build", "--positions=header"]
          assertBool out ("2 written" `isInfixOf` out)
          _ <- fails 1 dir ["build", "--check"]
          pure ()
      , testCase "several source directories; a clash of outputs is an error" $ do
          dir <- package "build-dirs" [("src/A.curly", moduleA), ("app/Main.curly", "let main: IO<Unit> = pure(Unit)\n")]
          _ <- succeeds dir ["build", "src", "app"]
          doesFileExist (dir </> "gen/Main.hs") >>= assertBool "gen/Main.hs missing"
          write (dir </> "app/A.curly") moduleA
          out <- fails 2 dir ["build", "src", "app"]
          assertBool out ("would all be written to gen/A.hs" `isInfixOf` out)
      , testCase "--check-output accepts the output" $ do
          dir <- package "build-check-output" twoModules
          _ <- succeeds dir ["build", "--check-output"]
          pure ()
      , testCase "a path with a double quote cannot be written into a LINE pragma" $ do
          dir <- package "build-quote" [("src/Odd\"Name.curly", moduleA)]
          out <- fails 1 dir ["build"]
          assertBool out ("emit/line-path" `isInfixOf` out)
      , testCase "unknown options and missing directories" $ do
          dir <- package "build-usage" twoModules
          out <- fails 2 dir ["build", "--frobnicate"]
          assertBool out ("unknown option --frobnicate" `isInfixOf` out)
          both <- fails 2 dir ["build", "--watch", "--check"]
          assertBool both ("cannot be combined" `isInfixOf` both)
          out' <- fails 2 dir ["build", "nowhere"]
          assertBool out' ("does not exist" `isInfixOf` out')
      , testCase "a lint warning is printed and does not fail the build" $ do
          dir <- package "build-lint-warning" [("src/A.curly", withWarning)]
          out <- succeeds dir ["build"]
          assertBool out ("src/A.curly:3:28: warning: [lint/return-last]" `isInfixOf` out)
          assertBool out ("1 written" `isInfixOf` out)
          doesFileExist (dir </> "gen/A.hs") >>= assertBool "no output"
      , testCase "a lint error fails the build like a syntax error" $ do
          dir <- package "build-lint-error" [("src/A.curly", withLintError), ("src/Sub/B.curly", moduleB)]
          out <- fails 1 dir ["build"]
          assertBool out ("src/A.curly:3:45: error: [lint/cons-as-annotation]" `isInfixOf` out)
          assertBool out ("1 failed" `isInfixOf` out)
          doesFileExist (dir </> "gen/A.hs") >>= assertBool "output of a file with a lint error" . not
          doesFileExist (dir </> "gen/Sub/B.hs") >>= assertBool "the other file was not generated"
      , testCase "lint options: off, a rule off, a rule as an error, everything as a warning" $ do
          dir <- package "build-lint-options" [("src/A.curly", withWarning)]
          quiet <- succeeds dir ["build", "--lint=off"]
          assertBool quiet (not ("lint/" `isInfixOf` quiet))
          one <- succeeds dir ["build", "--no-lint=return-last"]
          assertBool one (not ("lint/" `isInfixOf` one))
          code <- succeeds dir ["build", "--no-lint=L23"]
          assertBool code (not ("lint/" `isInfixOf` code))
          strict <- fails 1 dir ["build", "--lint-error=L23"]
          assertBool strict ("error: [lint/return-last]" `isInfixOf` strict)
          allErrors <- fails 1 dir ["build", "--lint=error"]
          assertBool allErrors ("error: [lint/return-last]" `isInfixOf` allErrors)
          dir' <- package "build-lint-downgrade" [("src/A.curly", withLintError)]
          soft <- succeeds dir' ["build", "--lint=warn"]
          assertBool soft ("warning: [lint/cons-as-annotation]" `isInfixOf` soft)
          softer <- succeeds dir' ["build", "--lint-warn=cons-as-annotation"]
          assertBool softer ("warning: [lint/cons-as-annotation]" `isInfixOf` softer)
      , testCase "a wrong lint option is a usage error" $ do
          dir <- package "build-lint-usage" twoModules
          out <- fails 2 dir ["build", "--no-lint=L99"]
          assertBool out ("unknown lint rule L99" `isInfixOf` out)
          out' <- fails 2 dir ["build", "--lint=loud"]
          assertBool out' ("--lint=loud" `isInfixOf` out')
      , testCase "a curly-ignore comment silences the finding" $ do
          dir <- package "build-lint-ignore"
            [("src/A.curly", "module A\n\nexport fn a(l: [Int]): Int = match (l) { (x : xs) -> 1; _ -> 0 } // curly-ignore: cons-as-annotation\n")]
          out <- succeeds dir ["build"]
          assertBool out (not ("lint/" `isInfixOf` out))
      , testCase "--help lists the lint rules" $ do
          dir <- package "build-help" []
          out <- succeeds dir ["build", "--help"]
          assertBool out ("--watch" `isInfixOf` out)
          assertBool out ("cons-as-annotation" `isInfixOf` out && "newline-prefix-operator" `isInfixOf` out)
      ]
  , testGroup "curly build --watch"
      [ testCase "translates what changes, survives errors, removes what is deleted" $ do
          dir <- package "watch" (twoModules ++ [("src/Keep.curly", "module Keep\n\nexport let k: Int = 0\n")])
          watching dir [] $ \process await -> do
            first <- await "curly: 3 file(s) translated"
            assertBool first ("3 written" `isInfixOf` first)
            _ <- await "curly: watching src"
            keepTime <- getModificationTime (dir </> "gen/Keep.hs")

            -- a change: only that file is translated again
            writeAtOnce dir "src/A.curly" (moduleA ++ "\nlet more: Int = 10\n")
            changed <- await "curly: "
            changed @?= "curly: 1 changed, 1 written, 0 removed"
            a <- readFile (dir </> "gen/A.hs")
            assertBool a ("more" `isInfixOf` a)

            -- an error: reported, the old output stays, the process goes on
            oldB <- readFile (dir </> "gen/Sub/B.hs")
            length oldB `seq` writeAtOnce dir "src/Sub/B.curly" "module Sub.B\n\nexport fn b(): Int = (1 +\n"
            failed <- await "curly: "
            failed @?= "curly: 1 changed, 0 written, 0 removed, 1 failed"
            getProcessExitCode process >>= (@?= Nothing)
            sameB <- readFile (dir </> "gen/Sub/B.hs")
            sameB @?= oldB

            -- the error is fixed
            writeAtOnce dir "src/Sub/B.curly" (moduleB ++ "\nlet b2: Int = 2\n")
            fixed <- await "curly: "
            fixed @?= "curly: 1 changed, 1 written, 0 removed"
            newB <- readFile (dir </> "gen/Sub/B.hs")
            assertBool newB ("b2" `isInfixOf` newB)

            -- a new file in a new directory
            writeAtOnce dir "src/New/C.curly" "module New.C\n\nexport let c: Int = 3\n"
            added <- await "curly: "
            added @?= "curly: 1 changed, 1 written, 0 removed"
            doesFileExist (dir </> "gen/New/C.hs") >>= assertBool "gen/New/C.hs missing"

            -- a deleted file
            removeFile (dir </> "src/A.curly")
            removed <- await "curly: "
            removed @?= "curly: 0 changed, 0 written, 1 removed"
            doesFileExist (dir </> "gen/A.hs") >>= assertBool "gen/A.hs still there" . not

            -- the file nobody touched was never written again
            keepTime' <- getModificationTime (dir </> "gen/Keep.hs")
            keepTime' @?= keepTime
            getProcessExitCode process >>= (@?= Nothing)
          err <- readFile (dir </> "stderr.txt")
          assertBool err ("src/Sub/B.curly:3:" `isInfixOf` err)
          manifest <- lines <$> readFile (dir </> "gen/.curly-manifest")
          sort (map (drop 2 . words) (drop 3 manifest))
            @?= [["Keep.hs", "src/Keep.curly"], ["New/C.hs", "src/New/C.curly"], ["Sub/B.hs", "src/Sub/B.curly"]]
          -- what the watcher left is what a build from scratch makes
          _ <- succeeds dir ["build", "--check"]
          pure ()
      , testCase "errors of the first build do not end it either" $ do
          dir <- package "watch-initial-error" [("src/A.curly", broken)]
          watching dir ["-q"] $ \process await -> do
            _ <- await "curly: watching src"
            getProcessExitCode process >>= (@?= Nothing)
            writeAtOnce dir "src/A.curly" moduleA
            waitFor (doesFileExist (dir </> "gen/A.hs"))
            getProcessExitCode process >>= (@?= Nothing)
      , testCase "curly.toml is watched: its files are translated again, a mistake in it is reported and survived" $ do
          dir <- package "watch-toml" [("src/A.curly", textModule), ("src/Sub/B.curly", moduleB)]
          watching dir [] $ \process await -> do
            _ <- await "curly: watching src"
            off <- readFile (dir </> "gen/A.hs")
            assertBool off ("NoOverloadedStrings" `isInfixOf` off)

            -- the file appears: every source it applies to is translated again
            length off `seq` writeAtOnce dir "curly.toml" "overloaded-strings = true\n"
            on <- await "curly: "
            on @?= "curly: 2 changed, 2 written, 0 removed"
            withText <- readFile (dir </> "gen/A.hs")
            assertBool withText (not ("NoOverloadedStrings" `isInfixOf` withText))

            -- a mistake: reported once, the outputs stay, the process goes on
            length withText `seq` writeAtOnce dir "curly.toml" "overloaded-strings = maybe\n"
            wrong <- await "curly: "
            wrong @?= "curly: 2 changed, 0 written, 0 removed, 2 failed"
            getProcessExitCode process >>= (@?= Nothing)
            kept <- readFile (dir </> "gen/A.hs")
            kept @?= withText

            -- corrected, with the setting off: back to the first translation
            writeAtOnce dir "curly.toml" "overloaded-strings = false\n"
            corrected <- await "curly: "
            corrected @?= "curly: 2 changed, 2 written, 0 removed"
            again <- readFile (dir </> "gen/A.hs")
            again @?= off
            getProcessExitCode process >>= (@?= Nothing)
          err <- readFile (dir </> "stderr.txt")
          length (filter ("error: [config]" `isInfixOf`) (lines err)) @?= 1
          _ <- succeeds dir ["build", "--check"]
          pure ()
      , testCase "changes are noticed promptly, whatever the mechanism: in a new directory, in a replaced one, in curly.toml" $ do
          -- Each step has three seconds.  A watcher that is told about
          -- changes, and not about these, would find them only when it
          -- looks without being told, which is later than that.
          dir <- package "watch-prompt" [("src/A.curly", textModule)]
          errFile <- openFile (dir </> "stderr.txt") WriteMode
          bracket
            (createProcess (proc "curly" ["build", "--watch"])
               { cwd = Just dir, std_out = CreatePipe, std_err = UseHandle errFile, std_in = NoStream, create_group = True })
            (\(_, _, _, ph) -> killGroup ph >> waitForProcess ph >> hClose errFile)
            $ \(_, out, _, _) -> case out of
                Nothing -> assertFailure "no pipe"
                Just h -> do
                  let soon = awaitLineWithin 3 h "curly: "
                      one = "curly: 1 changed, 1 written, 0 removed"
                  _ <- awaitLine h "curly: watching src"
                  -- a directory two levels deep, made together with its first file
                  write (dir </> "src/New/Deep/C.curly") "module New.Deep.C\n\nexport let c: Int = 3\n"
                  soon >>= (@?= one)
                  -- later files in it, and changes of them
                  threadDelay 300000
                  writeAtOnce dir "src/New/Deep/D.curly" "module New.Deep.D\n\nexport let d: Int = 4\n"
                  soon >>= (@?= one)
                  writeAtOnce dir "src/New/Deep/D.curly" "module New.Deep.D\n\nexport let d: Int = 5\n"
                  soon >>= (@?= one)
                  -- the directory is moved away and another made in its place
                  renameDirectory (dir </> "src/New") (dir </> "away")
                  soon >>= (@?= "curly: 0 changed, 0 written, 2 removed")
                  createDirectoryIfMissing True (dir </> "src/New/Deep")
                  threadDelay 300000
                  writeAtOnce dir "src/New/Deep/E.curly" "module New.Deep.E\n\nexport let e: Int = 6\n"
                  soon >>= (@?= one)
                  -- the project file, which is not below the source directory
                  writeAtOnce dir "curly.toml" "overloaded-strings = true\n"
                  soon >>= (@?= "curly: 2 changed, 2 written, 0 removed")
                  writeAtOnce dir "curly.toml" "overloaded-strings = maybe\n"
                  soon >>= (@?= "curly: 2 changed, 0 written, 0 removed, 2 failed")
                  removeFile (dir </> "curly.toml")
                  soon >>= (@?= "curly: 2 changed, 2 written, 0 removed")
          _ <- succeeds dir ["build", "--check"]
          pure ()
      , testCase "a curly.toml with a mistake does not end the first build of --watch either" $ do
          dir <- package "watch-toml-initial" [("src/A.curly", textModule), ("curly.toml", "overloaded-strings = perhaps\n")]
          watching dir ["-q"] $ \process await -> do
            _ <- await "curly: watching src"
            getProcessExitCode process >>= (@?= Nothing)
            writeAtOnce dir "curly.toml" "overloaded-strings = true\n"
            waitFor (doesFileExist (dir </> "gen/A.hs"))
            getProcessExitCode process >>= (@?= Nothing)
      ]
  , testGroup "curly.toml"
      [ testCase "without the file, and with the setting off: string literals are strings" $ do
          dir <- package "toml-off" [("src/A.curly", textModule)]
          _ <- succeeds dir ["build", "--check-output"]
          none <- readFile (dir </> "gen/A.hs")
          assertBool none ("NoOverloadedStrings" `isInfixOf` none && not ("as Curly" `isInfixOf` none))
          length none `seq` write (dir </> "curly.toml") "# nothing on\noverloaded-strings = false # yet\n"
          out <- succeeds dir ["build", "--check-output"]
          assertBool out ("0 written, 1 unchanged" `isInfixOf` out)
      , testCase "overloaded-strings = true: the extension and Text as a default type; a change rewrites the files" $ do
          dir <- package "toml-on" [("src/A.curly", textModule)]
          _ <- succeeds dir ["build"]
          write (dir </> "curly.toml") "\n  overloaded-strings=true\n"
          out <- succeeds dir ["build", "--check-output"]
          assertBool out ("1 written" `isInfixOf` out)
          hs <- readFile (dir </> "gen/A.hs")
          assertBool hs (", OverloadedStrings" `isInfixOf` hs && not ("NoOverloadedStrings" `isInfixOf` hs))
          assertBool hs ("import qualified Data.Text as Curly" `isInfixOf` hs && "default (Integer, Double, Curly.Text)" `isInfixOf` hs)
          _ <- succeeds dir ["build", "--check"]
          write (dir </> "curly.toml") ""
          stale <- fails 1 dir ["build", "--check"]
          assertBool stale ("gen/A.hs: out of date" `isInfixOf` stale)
      , testCase "a mistake in the file stops every command that translates" $ do
          dir <- package "toml-wrong" [("src/A.curly", textModule), ("curly.toml", "# settings\noverloaded-string = true\n")]
          let commands = [["build"], ["check", "src/A.curly"], ["src/A.curly", "src/A.curly", "out.hs"]]
          mapM_ (\args -> do
            out <- fails 1 dir args
            assertBool out ("curly.toml:2:1: error: [config]\n    unknown setting `overloaded-string`" `isInfixOf` out)) commands
          write (dir </> "curly.toml") "overloaded-strings = yes\n"
          mapM_ (\args -> do
            out <- fails 1 dir args
            assertBool out ("curly.toml:1:1: error: [config]\n    `overloaded-strings` is `true` or `false`" `isInfixOf` out)) commands
          doesFileExist (dir </> "gen/A.hs") >>= assertBool "output despite the error" . not
          doesFileExist (dir </> "out.hs") >>= assertBool "output despite the error" . not
      , testCase "the nearest file above a source counts, not the current directory" $ do
          dir <- package "toml-search"
            [ ("curly.toml", "overloaded-strings = true\n"), ("on/src/Deep/A.curly", textModule)
            , ("off/curly.toml", ""), ("off/src/A.curly", textModule) ]
          _ <- succeeds (dir </> "on") ["build"]
          on <- readFile (dir </> "on/gen/Deep/A.hs")
          assertBool on (not ("NoOverloadedStrings" `isInfixOf` on))
          _ <- succeeds (dir </> "off") ["build"]
          off <- readFile (dir </> "off/gen/A.hs")
          assertBool off ("NoOverloadedStrings" `isInfixOf` off)
      , testCase "the preprocessor looks from the original path, not from the temporary input" $ do
          dir <- package "toml-pgmf" [("pkg/curly.toml", "overloaded-strings = true\n"), ("pkg/src/Keep.txt", ""), ("tmp/in.hspp", textModule)]
          _ <- succeeds dir ["pkg/src/A.hs", "tmp/in.hspp", "tmp/on.hs"]
          on <- readFile (dir </> "tmp/on.hs")
          assertBool on (not ("NoOverloadedStrings" `isInfixOf` on))
          _ <- succeeds dir ["src/A.hs", "tmp/in.hspp", "tmp/off.hs"]
          off <- readFile (dir </> "tmp/off.hs")
          assertBool off ("NoOverloadedStrings" `isInfixOf` off)
      , testCase "a file does not choose its own extensions, and there is no -X" $ do
          dir <- package "toml-language" [("src/A.curly", "{-# LANGUAGE OverloadedStrings #-}\n" ++ textModule), ("src/B.curly", "{-# OPTIONS_GHC -XCPP #-}\n" ++ moduleA)]
          out <- fails 1 dir ["check", "src/A.curly"]
          assertBool out ("src/A.curly:1:1: error: [syntax/language-pragma]" `isPrefixOf` out && "curly.toml" `isInfixOf` out)
          _ <- fails 1 dir ["check", "src/B.curly"]
          mapM_ (\args -> do
            bad <- fails 2 dir args
            assertBool bad ("unknown" `isInfixOf` bad && "-XCPP" `isInfixOf` bad))
            [["build", "-XCPP"], ["check", "-XCPP", "src/A.curly"], ["fmt", "-XCPP", "src/A.curly"], ["A.hs", "src/B.curly", "out.hs", "-XCPP"]]
      ]
  , testGroup "preprocessor entry point (-pgmF)"
      [ testCase "the LINE pragma has the first argument verbatim; the input may be anywhere" $ do
          dir <- package "pgmf-basic" [("tmp/ghc123/input.hspp", "{-# OPTIONS_GHC -F -pgmF curly #-}\n" ++ moduleA)]
          _ <- succeeds dir ["./app/../app/A.hs", "tmp/ghc123/input.hspp", "tmp/out.hs"]
          out <- readFile (dir </> "tmp/out.hs")
          takeWhile (/= '\n') out @?= "{-# LINE 1 \"./app/../app/A.hs\" #-}"
          assertBool out (not ("pgmF" `isInfixOf` out))
          assertBool out (not ("curly-source-hash" `isInfixOf` out))
          assertBool out ("module A (A.a) where {" `isInfixOf` out)
      , testCase "other options of the OPTIONS_GHC pragma are kept" $ do
          dir <- package "pgmf-options" [("in.hs", "{-# OPTIONS_GHC -Wall -F -pgmF curly -Wno-unused-imports #-}\n" ++ moduleA)]
          _ <- succeeds dir ["A.hs", "in.hs", "out.hs"]
          out <- readFile (dir </> "out.hs")
          assertBool out ("{-# OPTIONS_GHC -Wall -Wno-unused-imports #-}" `isInfixOf` out)
      , testCase "a syntax error is reported in the original file and nothing is claimed" $ do
          dir <- package "pgmf-error" [("in.hs", "{-# OPTIONS_GHC -F -pgmF curly #-}\n" ++ broken)]
          out <- fails 1 dir ["src/A.hs", "in.hs", "out.hs"]
          assertBool out ("src/A.hs:" `isPrefixOf` out)
          assertBool out (not ("in.hs" `isInfixOf` out))
      , testCase "input that went through cpp is rejected" $ do
          dir <- package "pgmf-cpp" [("in.hs", "# 1 \"A.hs\"\n" ++ moduleA)]
          out <- fails 1 dir ["A.hs", "in.hs", "out.hs"]
          assertBool out ("pgmf/cpp" `isInfixOf` out)
      , testCase "--positions=header and --check-output as -optF arguments" $ do
          dir <- package "pgmf-optf" [("in.hs", "{-# OPTIONS_GHC -F -pgmF curly #-}\n" ++ moduleA)]
          _ <- succeeds dir ["A.hs", "in.hs", "out.hs", "--positions=header", "--check-output"]
          out <- readFile (dir </> "out.hs")
          assertBool out (not ("COLUMN" `isInfixOf` out))
      , testCase "a lint warning goes to stderr and the output is written" $ do
          dir <- package "pgmf-lint-warning" [("in.hs", "{-# OPTIONS_GHC -F -pgmF curly #-}\n" ++ withWarning)]
          out <- succeeds dir ["src/A.hs", "in.hs", "out.hs"]
          assertBool out ("src/A.hs:4:28: warning: [lint/return-last]" `isInfixOf` out)
          doesFileExist (dir </> "out.hs") >>= assertBool "no output"
      , testCase "a lint error fails the preprocessor; lint options come as -optF arguments" $ do
          dir <- package "pgmf-lint-error" [("in.hs", "{-# OPTIONS_GHC -F -pgmF curly #-}\n" ++ withLintError)]
          out <- fails 1 dir ["src/A.hs", "in.hs", "out.hs"]
          assertBool out ("src/A.hs:4:45: error: [lint/cons-as-annotation]" `isInfixOf` out)
          doesFileExist (dir </> "out.hs") >>= assertBool "output despite the error" . not
          off <- succeeds dir ["src/A.hs", "in.hs", "out.hs", "--lint=off"]
          off @?= ""
          one <- succeeds dir ["src/A.hs", "in.hs", "out.hs", "--no-lint=L1"]
          one @?= ""
          bad <- fails 2 dir ["src/A.hs", "in.hs", "out.hs", "--no-lint=nonsense"]
          assertBool bad ("unknown lint rule nonsense" `isInfixOf` bad)
      ]
  , testGroup "curly check"
      [ testCase "a clean file" $ do
          dir <- package "check-clean" twoModules
          out <- succeeds dir ["check", "src/A.curly", "src/Sub/B.curly"]
          out @?= ""
      , testCase "a file with an error: exit code 1, GHC-style position" $ do
          dir <- package "check-error" [("src/A.curly", broken)]
          out <- fails 1 dir ["check", "src/A.curly"]
          assertBool out ("src/A.curly:" `isPrefixOf` out && ": error: [" `isInfixOf` out)
      , testCase "a lint warning: printed, exit code 0" $ do
          dir <- package "check-lint-warning" [("src/A.curly", withWarning)]
          out <- succeeds dir ["check", "src/A.curly"]
          assertBool out ("src/A.curly:3:28: warning: [lint/return-last]" `isPrefixOf` out)
      , testCase "a lint error: exit code 1; the options change the level" $ do
          dir <- package "check-lint-error" [("src/A.curly", withLintError), ("src/W.curly", withWarning)]
          out <- fails 1 dir ["check", "src/A.curly"]
          assertBool out ("src/A.curly:3:45: error: [lint/cons-as-annotation]" `isPrefixOf` out)
          off <- succeeds dir ["check", "--lint=off", "src/A.curly", "src/W.curly"]
          off @?= ""
          one <- succeeds dir ["check", "--no-lint=cons-as-annotation,L23", "src/A.curly", "src/W.curly"]
          one @?= ""
          soft <- succeeds dir ["check", "--lint-warn=L1", "src/A.curly"]
          assertBool soft ("warning: [lint/cons-as-annotation]" `isInfixOf` soft)
          strict <- fails 1 dir ["check", "--lint=error", "src/W.curly"]
          assertBool strict ("error: [lint/return-last]" `isInfixOf` strict)
          bad <- fails 2 dir ["check", "--lint-error=L99", "src/W.curly"]
          assertBool bad ("unknown lint rule L99" `isInfixOf` bad)
      , testCase "--gen-dir: the generated file must come from this content" $ do
          dir <- package "check-gen-dir" twoModules
          none <- fails 1 dir ["check", "--gen-dir", "gen", "src/A.curly"]
          assertBool none ("gen: error: [gen/no-manifest]" `isInfixOf` none)
          _ <- succeeds dir ["build", "-q"]
          fresh <- succeeds dir ["check", "--gen-dir", "gen", "src/A.curly", "./src/Sub/B.curly"]
          fresh @?= ""
          -- edited, not regenerated
          write (dir </> "src/A.curly") (moduleA ++ "\nlet more: Int = 0\n")
          stale <- fails 1 dir ["check", "--gen-dir=gen", "src/A.curly", "src/Sub/B.curly"]
          assertBool stale ("src/A.curly:1:1: error: [gen/stale]" `isInfixOf` stale)
          assertBool stale (not ("B.curly" `isInfixOf` stale))
          -- without the option the directory is not looked at
          _ <- succeeds dir ["check", "src/A.curly"]
          -- the settings changed, the directory was not regenerated
          _ <- succeeds dir ["build", "-q"]
          write (dir </> "curly.toml") "overloaded-strings = true\n"
          settings <- fails 1 dir ["check", "--gen-dir", "gen", "src/A.curly", "src/Sub/B.curly"]
          assertBool settings ("src/A.curly:1:1: error: [gen/stale]" `isInfixOf` settings && "src/Sub/B.curly:1:1: error: [gen/stale]" `isInfixOf` settings)
          assertBool settings ("curly.toml" `isInfixOf` settings)
          _ <- succeeds dir ["build", "-q"]
          _ <- succeeds dir ["check", "--gen-dir", "gen", "src/A.curly", "src/Sub/B.curly"]
          write (dir </> "curly.toml") "# the default\noverloaded-strings = false\n"
          back <- fails 1 dir ["check", "--gen-dir", "gen", "src/A.curly"]
          assertBool back ("src/A.curly:1:1: error: [gen/stale]" `isInfixOf` back)
          removeFile (dir </> "curly.toml")
          _ <- succeeds dir ["build", "-q"]
          _ <- succeeds dir ["check", "--gen-dir", "gen", "src/A.curly"]
          -- a file the directory knows nothing about
          write (dir </> "src/New.curly") "module New\n\nexport let n: Int = 1\n"
          new <- fails 1 dir ["check", "--gen-dir", "gen", "src/New.curly"]
          assertBool new ("src/New.curly:1:1: error: [gen/missing]" `isInfixOf` new)
          -- an output that was deleted
          removeFile (dir </> "gen/Sub/B.hs")
          gone <- fails 1 dir ["check", "--gen-dir", "gen", "src/Sub/B.curly"]
          assertBool gone ("src/Sub/B.curly:1:1: error: [gen/missing]" `isInfixOf` gone)
          -- nothing was written by any of this
          doesFileExist (dir </> "gen/New.hs") >>= assertBool "check wrote an output" . not
      , testCase "an error only the emitter finds is reported, as by build" $ do
          dir <- package "check-emit"
            [ ("src/A.curly", "module A\n\nexport fn `type`(x: Int): Int = x\n")
            , ("src/Ok.curly", "module Ok\n\nexport fn `rec`(x: Int): Int = x\n") ]
          out <- fails 1 dir ["check", "src/A.curly"]
          assertBool out ("src/A.curly:3:11: error: [emit/escaped-keyword]" `isPrefixOf` out)
          ok <- succeeds dir ["check", "src/Ok.curly"]
          ok @?= ""
          built <- fails 1 dir ["build"]
          assertBool built ("src/A.curly:3:11: error: [emit/escaped-keyword]" `isInfixOf` built)
          -- check wrote nothing
          doesDirectoryExist (dir </> "gen") >>= \made -> when made $
            listDirectory (dir </> "gen") >>= \fs -> assertBool (show fs) ("A.hs" `notElem` fs)
      , testCase "--help lists the options and the lint rules" $ do
          dir <- package "check-help" []
          out <- succeeds dir ["check", "--help"]
          assertBool out ("--gen-dir" `isInfixOf` out && "shadowing-let" `isInfixOf` out && "glued-operator" `isInfixOf` out)
      , testCase "--help and -h: on standard output, exit code 0, wherever they stand" $ do
          dir <- package "help" []
          top <- mapM (\args -> curly dir args) [["--help"], ["-h"], ["--help", "build"]]
          assertBool (show top) (all (\(code, out, err) -> code == ExitSuccess && "usage: curly build" `isPrefixOf` out && null err) top)
          sub <- mapM (\args -> curly dir args) [["build", "--help"], ["build", "-h"], ["check", "-h"], ["check", "src/A.curly", "--help"]]
          assertBool (show sub) (all (\(code, out, err) -> code == ExitSuccess && "usage: curly " `isPrefixOf` out && null err) sub)
          bad <- fails 2 dir ["--hlep"]
          assertBool bad ("usage: curly" `isInfixOf` bad)
      , testCase "a directory: its .curly files and the .hs files with curly as their preprocessor, in the order of their paths" $ do
          dir <- package "check-directory"
            [ ("src/A.curly", moduleA), ("src/Sub/B.curly", broken), ("src/Sub/P.hs", preprocessorLine ++ withLintError)
            , ("src/Plain.hs", haskell), ("src/.hidden/C.curly", broken), ("src/notes.txt", broken)
            , ("clean/A.curly", moduleA), ("clean/P.hs", preprocessorLine ++ moduleA), ("clean/Plain.hs", haskell)
            , ("empty/Plain.hs", haskell), ("empty/notes.txt", broken) ]
          out <- fails 1 dir ["check", "src"]
          nub [takeWhile (/= ':') l | l <- lines out, ": error: [" `isInfixOf` l] @?= ["src/Sub/B.curly", "src/Sub/P.hs"]
          assertBool out ("[lint/cons-as-annotation]" `isInfixOf` out)
          -- the options are those of every file
          quiet <- fails 1 dir ["check", "--lint=off", "src"]
          nub [takeWhile (/= ':') l | l <- lines quiet, ": error: [" `isInfixOf` l] @?= ["src/Sub/B.curly"]
          -- nothing to say, and nothing to look at
          succeeds dir ["check", "clean"] >>= (@?= "")
          succeeds dir ["check", "empty"] >>= (@?= "")
          -- a directory next to a file: the worst of all
          mixed <- fails 1 dir ["check", "clean", "src/Sub/B.curly"]
          assertBool mixed ("src/Sub/B.curly:" `isPrefixOf` mixed)
          -- a file that is named is checked whatever it is
          named <- fails 1 dir ["check", "src/Plain.hs"]
          assertBool named ("src/Plain.hs:" `isPrefixOf` named)
      , testCase "a directory with --gen-dir: every file of it is looked up" $ do
          dir <- package "check-directory-gen" twoModules
          _ <- succeeds dir ["build"]
          succeeds dir ["check", "--gen-dir", "gen", "src"] >>= (@?= "")
          write (dir </> "src/Sub/B.curly") (moduleB ++ "\nexport let c: Int = 2\n")
          stale <- fails 1 dir ["check", "--gen-dir", "gen", "src"]
          [takeWhile (/= ':') l | l <- lines stale, ": error: [" `isInfixOf` l] @?= ["src/Sub/B.curly"]
          assertBool stale ("[gen/stale]" `isInfixOf` stale)
      , testCase "a directory with --dump-tokens or --dump-cst is a usage error" $ do
          dir <- package "check-directory-dump" twoModules
          tokens <- fails 2 dir ["check", "--dump-tokens", "src"]
          assertBool tokens ("take files, not a directory" `isInfixOf` tokens)
          tree <- fails 2 dir ["check", "src/A.curly", "--dump-cst", "src/Sub"]
          assertBool tree ("take files, not a directory" `isInfixOf` tree)
      , testCase "--dump-cst prints the tree" $ do
          dir <- package "check-dump" twoModules
          out <- succeeds dir ["check", "--dump-cst", "src/A.curly"]
          assertBool out ("KModule" `isPrefixOf` out)
      , testCase "--version" $ do
          dir <- package "version" []
          out <- succeeds dir ["--version"]
          assertBool out ("curly 0.1.0.0" `isPrefixOf` out && "\n" `isSuffixOf` out)
      ]
  , testGroup "curly diag"
      [ testCase "build output from standard input: a hint after the message, before the excerpt" $ do
          dir <- package "diag-stdin" [("src/Main.curly", letBind)]
          (code, out, err) <- curlyWith dir ["diag", "--raw-messages"] ghcOutput
          (code, err) @?= (ExitSuccess, "")
          lines out @?=
            take 4 (lines ghcOutput)
            ++ ["    curly: `line` is bound with `let line = getLine`, which names the action without running it. To run it and bind its result write `let line = getLine?`."]
            ++ drop 4 (lines ghcOutput)
      , testCase "the types of GHC's messages are written in curly notation; --raw-messages leaves them" $ do
          dir <- package "diag-types" [("src/Main.curly", letBind)]
          (code, out, _) <- curlyWith dir ["diag"] ghcOutput
          code @?= ExitSuccess
          -- the message changes, the excerpt and the hint do not
          take 5 (drop 2 (lines out)) @?=
            [ "src/Main.curly:5:12: error: [GHC-83865]"
            , "    * Couldn't match expected type `String' with actual type `IO<String>'"
            , "    curly: `line` is bound with `let line = getLine`, which names the action without running it. To run it and bind its result write `let line = getLine?`."
            , "  |"
            , "5 |   putStrLn(line)" ]
          (_, raw, _) <- curlyWith dir ["diag", "--raw-messages"] ghcOutput
          assertBool raw ("actual type `IO String'" `isInfixOf` raw)
      , testCase "messages about Haskell modules stay in Haskell notation; a source with curly as its preprocessor is curly" $ do
          dir <- package "diag-haskell"
            [ ("app/Plain.hs", "module Plain where\n")
            , ("app/Main.hs", "{-# OPTIONS_GHC -F -pgmF curly #-}\n" ++ letBind) ]
          let report file = file ++ ":5:12: error: [GHC-83865]\n    • Couldn't match expected type ‘Maybe Int’ with actual type ‘IO String’\n"
          (_, plain, _) <- curlyWith dir ["diag"] (report "app/Plain.hs")
          plain @?= report "app/Plain.hs"
          (_, pgmf, _) <- curlyWith dir ["diag"] (report "app/Main.hs")
          assertBool pgmf ("expected type ‘Maybe<Int>’ with actual type ‘IO<String>’" `isInfixOf` pgmf)
          -- a file that is not there is judged by its name
          (_, gone, _) <- curlyWith dir ["diag"] (report "src/Gone.curly" ++ report "src/Gone.hs")
          gone @?= "src/Gone.curly:5:12: error: [GHC-83865]\n    • Couldn't match expected type ‘Maybe<Int>’ with actual type ‘IO<String>’\n" ++ report "src/Gone.hs"
      , testCase "a warning about an incomplete match keeps the patterns, in curly notation; --raw-messages leaves them" $ do
          let shapes = "data Shape { Dot, Circle(Double), Rect(Double, Double) }\n\nfn area(s: Shape): Double = match (s) {\n  Dot -> 0\n}\n"
              warning = unlines
                [ "src/Main.curly:3:28: warning: [GHC-62161] [-Wincomplete-patterns]"
                , "    Pattern match(es) are non-exhaustive"
                , "    In a case alternative:"
                , "        Patterns of type ‘Shape’ not matched:"
                , "            Circle _"
                , "            Rect _ _"
                , "  |"
                , "3 | fn area(s: Shape): Double = match (s) {"
                , "  |                             ^^^^^^^^^^^..." ]
          dir <- package "diag-match" [("src/Main.curly", shapes)]
          (_, out, _) <- curlyWith dir ["diag"] warning
          lines out @?=
            take 2 (lines warning)
            ++ ["    In a `match`:", "        Patterns of type ‘Shape’ not matched:", "            Circle(_)", "            Rect(_, _)"]
            ++ drop 6 (lines warning)
          (_, raw, _) <- curlyWith dir ["diag", "--raw-messages"] warning
          raw @?= warning
      , testCase "curly's own diagnostics in a build are not rewritten" $ do
          dir <- package "diag-own" [("src/Main.curly", letBind)]
          let own = "src/Main.curly:4:3: warning: [lint/return-last]\n    the type `IO String' is not what `let' binds here\n"
          (_, out, _) <- curlyWith dir ["diag"] own
          out @?= own
      , testCase "output without anything to say about is passed through unchanged" $ do
          dir <- package "diag-plain" [("src/Main.curly", letBind)]
          let other = "Resolving dependencies...\nsrc/Main.curly:1:8: error: [GHC-87110]\n    Could not load module `X'\n\nsrc/Missing.curly:5:12: error:\n    Couldn't match expected type `String' with actual type `Bool'\nError: [Cabal-7125]\n"
          (code, out, _) <- curlyWith dir ["diag"] other
          (code, out) @?= (ExitSuccess, other)
      , testCase "a command: its output on standard output, both streams, and its exit code" $ do
          dir <- package "diag-command" [("src/Main.curly", letBind), ("out.txt", ghcOutput)]
          (code, out, err) <- curly dir ["diag", "--", "sh", "-c", "echo building; cat out.txt >&2; exit 3"]
          (code, err) @?= (ExitFailure 3, "")
          assertBool out ("building\n" `isPrefixOf` out && "    curly: `line` is bound with" `isInfixOf` out && "5 |   putStrLn(line)" `isInfixOf` out)
          ok <- succeeds dir ["diag", "--", "sh", "-c", "exit 0"]
          ok @?= ""
      , testCase "the arguments after -- belong to the command" $ do
          dir <- package "diag-args" []
          out <- succeeds dir ["diag", "--", "echo", "--help", "-x", "--"]
          out @?= "--help -x --\n"
      , testCase "a path relative to a package below the current directory" $ do
          dir <- package "diag-packages" [("pkg-a/pkg-a.cabal", "name: pkg-a\n"), ("pkg-a/src/Main.curly", letBind), ("pkg-b/pkg-b.cabal", "name: pkg-b\n"), ("pkg-b/src/Main.curly", moduleA)]
          (_, out, _) <- curlyWith dir ["diag"] ("Building executable 'x' for pkg-a-0.1.0.0...\n" ++ ghcOutput)
          assertBool out ("    curly: `line` is bound with" `isInfixOf` out)
          -- the other package has a file of that name, without that mistake
          (_, other, _) <- curlyWith dir ["diag"] ("Building executable 'x' for pkg-b-0.1.0.0...\n" ++ ghcOutput)
          assertBool other (not ("    curly: " `isInfixOf` other))
      , testCase "the output of stack: the padded `package> ` stays in front of every line, absolute paths" $ do
          dir <- package "diag-stack" [("pkg-a/pkg-a.cabal", "name: pkg-a\n"), ("pkg-a/src/Main.curly", letBind)]
          root <- makeAbsolute dir
          -- the lines of `stack build` for a project of several packages
          let stack = unlines . map ("pkg-a        > " ++)
              message types =
                [ "[1 of 1] Compiling Main"
                , ""
                , root </> "pkg-a/src/Main.curly:5:12: error: [GHC-83865]"
                , "    \8226 Couldn't match type: " ++ fst types
                , "                     with: [Char]"
                , "      Expected: String"
                , "        Actual: " ++ fst types
                , "    \8226 In the first argument of \8216putStrLn\8217, namely \8216line\8217" ]
                ++ snd types ++
                [ "   |"
                , "5 |   putStrLn(line)"
                , "   |            ^^^^" ]
              hint = "    curly: `line` is bound with `let line = getLine`, which names the action without running it. To run it and bind its result write `let line = getLine?`."
          (code, out, _) <- curlyWith dir ["diag"] (stack (message ("IO String", [])))
          code @?= ExitSuccess
          out @?= stack (message ("IO<String>", [hint]))
          (_, raw, _) <- curlyWith dir ["diag", "--raw-messages"] (stack (message ("IO String", [])))
          raw @?= stack (message ("IO String", [hint]))
      , testCase "a diagnostic written as JSON stays one line" $ do
          dir <- package "diag-json" [("src/Main.curly", letBind)]
          let json = "{\"span\":{\"file\":\"src/Main.curly\",\"start\":{\"line\":5,\"column\":12},\"end\":{\"line\":5,\"column\":16}},\"severity\":\"Error\",\"message\":[\"Couldn't match expected type `String' with actual type `IO String'\"]}\n"
          (_, out, _) <- curlyWith dir ["diag"] json
          out @?= json
      , testCase "usage errors and --help" $ do
          dir <- package "diag-usage" []
          none <- fails 2 dir ["diag", "--"]
          assertBool none ("no command after `--`" `isInfixOf` none)
          unknown <- fails 2 dir ["diag", "cabal", "build"]
          assertBool unknown ("unknown option cabal" `isInfixOf` unknown && "after `--`" `isInfixOf` unknown)
          missing <- fails 2 dir ["diag", "--", "no-such-program-for-curly-tests"]
          assertBool missing ("cannot run no-such-program-for-curly-tests" `isInfixOf` missing)
          help <- succeeds dir ["diag", "--help"]
          assertBool help ("usage: curly diag [OPTIONS] -- COMMAND" `isPrefixOf` help)
          top <- succeeds dir ["--help"]
          assertBool top ("curly diag" `isInfixOf` top)
      ]
  , testGroup "curly fmt"
      [ testCase "one file: the formatted text on standard output, the file untouched" $ do
          dir <- package "fmt-stdout" [("A.curly", messy)]
          (code, out, err) <- curly dir ["fmt", "A.curly"]
          (code, out, err) @?= (ExitSuccess, tidy, "")
          readFile (dir </> "A.curly") >>= (@?= messy)
      , testCase "--stdin: from standard input to standard output" $ do
          dir <- package "fmt-stdin" []
          (code, out, err) <- curlyWith dir ["fmt", "--stdin"] messy
          (code, out, err) @?= (ExitSuccess, tidy, "")
          (code', out', _) <- curlyWith dir ["fmt", "--stdin", "--check"] messy
          (code', out') @?= (ExitFailure 1, "<stdin>\n")
          (code'', out'', _) <- curlyWith dir ["fmt", "--stdin", "--check"] tidy
          (code'', out'') @?= (ExitSuccess, "")
      , testCase "--write: rewrites what changes, lists it, keeps the rest and the permissions" $ do
          dir <- package "fmt-write" [("src/A.curly", messy), ("src/Sub/B.curly", tidy), ("src/.hidden/C.curly", messy), ("src/notes.txt", messy)]
          setPermissions (dir </> "src/A.curly") . setOwnerExecutable True =<< getPermissions (dir </> "src/A.curly")
          before <- getModificationTime (dir </> "src/Sub/B.curly")
          out <- succeeds dir ["fmt", "-w", "src"]
          lines out @?= ["src/A.curly"]
          readFile (dir </> "src/A.curly") >>= (@?= tidy)
          executable <$> getPermissions (dir </> "src/A.curly") >>= (@?= True)
          readFile (dir </> "src/.hidden/C.curly") >>= (@?= messy)
          readFile (dir </> "src/notes.txt") >>= (@?= messy)
          getModificationTime (dir </> "src/Sub/B.curly") >>= (@?= before)
          again <- succeeds dir ["fmt", "--write", "src"]
          again @?= ""
          names <- listDirectory (dir </> "src")
          sort names @?= [".hidden", "A.curly", "Sub", "notes.txt"]
      , testCase "--check: lists the files that are not formatted, exit code 1, writes nothing" $ do
          dir <- package "fmt-check" [("src/A.curly", messy), ("src/B.curly", tidy)]
          (code, out, err) <- curly dir ["fmt", "--check", "src", "src/B.curly"]
          (code, out, err) @?= (ExitFailure 1, "src/A.curly\n", "")
          readFile (dir </> "src/A.curly") >>= (@?= messy)
          clean <- succeeds dir ["fmt", "--check", "src/B.curly"]
          clean @?= ""
      , testCase "a file with syntax errors is reported and left alone; the others are still done" $ do
          dir <- package "fmt-errors" [("src/A.curly", messy), ("src/Bad.curly", broken)]
          (code, out, err) <- curly dir ["fmt", "-w", "src"]
          code @?= ExitFailure 1
          out @?= "src/A.curly\n"
          assertBool err ("src/Bad.curly:" `isPrefixOf` err && "error: [syntax/" `isInfixOf` err)
          readFile (dir </> "src/Bad.curly") >>= (@?= broken)
          readFile (dir </> "src/A.curly") >>= (@?= tidy)
          (code', out', err') <- curly dir ["fmt", "--check", "src"]
          (code', out') @?= (ExitFailure 1, "")
          assertBool err' ("src/Bad.curly:" `isPrefixOf` err')
          (code'', out'', _) <- curlyWith dir ["fmt", "--stdin"] broken
          (code'', out'') @?= (ExitFailure 1, "")
      , testCase "--width" $ do
          dir <- package "fmt-options" [("W.curly", "let w = f(aaaaaaaaaa, bbbbbbbbbb, cccccccccc)\n")]
          narrow <- succeeds dir ["fmt", "--width", "30", "W.curly"]
          narrow @?= "let w = f(\n  aaaaaaaaaa,\n  bbbbbbbbbb,\n  cccccccccc\n)\n"
      , testCase "a directory also stands for the .hs files that have curly as their preprocessor" $ do
          dir <- package "fmt-preprocessed"
            [ ("src/A.curly", messy), ("src/P.hs", preprocessorLine ++ messy), ("src/Q.hs", "{-# OPTIONS_GHC -Wall #-}\n" ++ preprocessorLine ++ messy)
            , ("src/Plain.hs", haskell), ("src/Other.hs", "{-# OPTIONS_GHC -F -pgmF other #-}\n" ++ haskell)
            , ("src/Late.hs", haskell ++ preprocessorLine), ("src/.hidden/P.hs", preprocessorLine ++ messy) ]
          (code, out, err) <- curly dir ["fmt", "--check", "src"]
          (code, lines out, err) @?= (ExitFailure 1, ["src/A.curly", "src/P.hs", "src/Q.hs"], "")
          written <- succeeds dir ["fmt", "-w", "src"]
          lines written @?= ["src/A.curly", "src/P.hs", "src/Q.hs"]
          readFile (dir </> "src/P.hs") >>= (@?= preprocessorLine ++ tidy)
          readFile (dir </> "src/Plain.hs") >>= (@?= haskell)
          readFile (dir </> "src/Other.hs") >>= (@?= "{-# OPTIONS_GHC -F -pgmF other #-}\n" ++ haskell)
          readFile (dir </> "src/Late.hs") >>= (@?= haskell ++ preprocessorLine)
          readFile (dir </> "src/.hidden/P.hs") >>= (@?= preprocessorLine ++ messy)
          -- a file that is named is formatted whatever it is
          (code', _, err') <- curly dir ["fmt", "--check", "src/Plain.hs"]
          code' @?= ExitFailure 1
          assertBool err' ("src/Plain.hs:" `isPrefixOf` err')
      , testCase "check: a missing file" $ do
          dir <- package "check-paths" [("src/C.curly", tidy)]
          missing <- fails 1 dir ["check", "Missing.curly"]
          assertBool missing ("Missing.curly: error: [io/read]" `isPrefixOf` missing)
      , testCase "usage errors and --help" $ do
          dir <- package "fmt-usage" [("A.curly", tidy), ("B.curly", tidy), ("src/C.curly", tidy)]
          none <- fails 2 dir ["fmt"]
          assertBool none ("no input files" `isInfixOf` none)
          several <- fails 2 dir ["fmt", "A.curly", "B.curly"]
          assertBool several ("--write or --check" `isInfixOf` several)
          tree <- fails 2 dir ["fmt", "src"]
          assertBool tree ("--write or --check" `isInfixOf` tree)
          both <- fails 2 dir ["fmt", "-w", "--check", "A.curly"]
          assertBool both ("cannot be combined" `isInfixOf` both)
          stdinFile <- fails 2 dir ["fmt", "--stdin", "A.curly"]
          assertBool stdinFile ("--stdin takes no files" `isInfixOf` stdinFile)
          stdinWrite <- fails 2 dir ["fmt", "--stdin", "-w"]
          assertBool stdinWrite ("cannot be combined" `isInfixOf` stdinWrite)
          unknown <- fails 2 dir ["fmt", "--frobnicate", "A.curly"]
          assertBool unknown ("unknown option --frobnicate" `isInfixOf` unknown)
          width <- fails 2 dir ["fmt", "--width", "wide", "A.curly"]
          assertBool width ("--width needs a positive number" `isInfixOf` width)
          missing <- fails 1 dir ["fmt", "--check", "Missing.curly"]
          assertBool missing ("Missing.curly" `isInfixOf` missing)
          help <- succeeds dir ["fmt", "--help"]
          assertBool help ("usage: curly fmt [OPTIONS] FILE|DIR..." `isPrefixOf` help)
          top <- succeeds dir ["--help"]
          assertBool top ("curly fmt" `isInfixOf` top)
      ]
  , testGroup "curly migrate"
      [ testCase "the example package: to the preprocessor layout and back, ending in the same fileTree" $ do
          dir <- exampleCopy "migrate-example"
          _ <- succeeds dir ["build", "-q"]
          before <- fileTree dir
          there <- succeeds dir ["migrate", "--to=pgmf"]
          pgmf <- fileTree dir
          map fst pgmf @?= ["README.md", "cabal.project", "curly.toml", "expected-output.txt", "src/Main.hs", "src/WordFreq/Count.hs", "stack.yaml", "wordfreq.cabal"]
          -- the source behind the line that makes curly the preprocessor
          lookup "src/Main.hs" pgmf @?= fmap (pgmfLine ++) (lookup "src/Main.curly" before)
          assertBool there ("src/Main.curly -> src/Main.hs" `isInfixOf` there && "removed gen/Main.hs" `isInfixOf` there
                            && "removed gen/.curly-manifest" `isInfixOf` there)
          assertBool there ("hs-source-dirs:      put src in place of gen" `isInfixOf` there
                            && "extra-source-files:  take out src/Main.curly, src/WordFreq/Count.curly" `isInfixOf` there
                            && "build-tool-depends:" `isInfixOf` there && "ghc-options:" `isInfixOf` there)
          back <- succeeds dir ["migrate", "--to=gen"]
          restored <- fileTree dir
          restored @?= before
          assertBool back ("src/Main.hs -> src/Main.curly" `isInfixOf` back && "src/Main.curly -> gen/Main.hs" `isInfixOf` back)
          assertBool back ("hs-source-dirs:      put gen in place of src" `isInfixOf` back
                            && "extra-source-files:  add src/Main.curly, src/WordFreq/Count.curly" `isInfixOf` back)
          -- the cabal file is the user's
          lookup "wordfreq.cabal" restored @?= lookup "wordfreq.cabal" before
      , testCase "--dry-run prints the same plan and changes nothing, in both directions" $ do
          dir <- exampleCopy "migrate-dry-run"
          _ <- succeeds dir ["build", "-q"]
          generated <- fileTree dir
          plan <- succeeds dir ["migrate", "--to=pgmf", "--dry-run"]
          assertBool plan ("dry run" `isInfixOf` plan && "src/Main.curly -> src/Main.hs" `isInfixOf` plan
                           && "would remove gen/Main.hs" `isInfixOf` plan && "would remove gen/\n" `isInfixOf` plan)
          fileTree dir >>= (@?= generated)
          _ <- succeeds dir ["migrate", "--to=pgmf"]
          preprocessed <- fileTree dir
          planBack <- succeeds dir ["migrate", "--to=gen", "-n"]
          assertBool planBack ("src/Main.hs -> src/Main.curly" `isInfixOf` planBack && "would run `curly build`" `isInfixOf` planBack)
          fileTree dir >>= (@?= preprocessed)
      , testCase "a second run finds nothing to do" $ do
          dir <- exampleCopy "migrate-idempotent"
          _ <- succeeds dir ["build", "-q"]
          generated <- fileTree dir
          already <- succeeds dir ["migrate", "--to=gen"]
          assertBool already ("nothing to do" `isInfixOf` already)
          fileTree dir >>= (@?= generated)
          _ <- succeeds dir ["migrate", "--to=pgmf"]
          preprocessed <- fileTree dir
          again <- succeeds dir ["migrate", "--to=pgmf"]
          assertBool again ("nothing to do" `isInfixOf` again)
          fileTree dir >>= (@?= preprocessed)
      , testCase "only files that curly build wrote are removed" $ do
          dir <- package "migrate-foreign" twoModules
          _ <- succeeds dir ["build", "-q"]
          -- an output that was edited by hand, and a file curly knows nothing about
          appendFile (dir </> "gen" </> "A.hs") "-- by hand\n"
          write (dir </> "gen" </> "Other.hs") "module Other where\n"
          edited <- readFile (dir </> "gen" </> "A.hs")
          out <- succeeds dir ["migrate", "--to=pgmf"]
          assertBool out ("kept gen/A.hs" `isInfixOf` out && "removed gen/Sub/B.hs" `isInfixOf` out && "gen is kept" `isInfixOf` out)
          files <- fileTree dir
          map fst files @?= ["gen/A.hs", "gen/Other.hs", "src/A.hs", "src/Sub/B.hs"]
          lookup "gen/A.hs" files @?= Just edited
          -- and going back does not overwrite them
          back <- fails 1 dir ["migrate", "--to=gen"]
          assertBool back ("gen/A.hs exists and `curly build` did not write it" `isInfixOf` back && "nothing was changed" `isInfixOf` back)
          fileTree dir >>= (@?= files)
      , testCase "without a manifest nothing in the output directory is touched" $ do
          dir <- package "migrate-no-manifest" (("gen/A.hs", "module A where\n") : twoModules)
          out <- succeeds dir ["migrate", "--to=pgmf"]
          assertBool out ("gen has no manifest" `isInfixOf` out)
          files <- fileTree dir
          map fst files @?= ["gen/A.hs", "src/A.hs", "src/Sub/B.hs"]
      , testCase "a file in the way stops the run before anything is changed" $ do
          dir <- package "migrate-conflict" (("src/Sub/B.hs", "module Sub.B where\n") : twoModules)
          before <- fileTree dir
          out <- fails 1 dir ["migrate", "--to=pgmf"]
          assertBool out ("src/Sub/B.hs exists already" `isInfixOf` out && "nothing was changed" `isInfixOf` out)
          fileTree dir >>= (@?= before)
          dir2 <- package "migrate-conflict-gen" [("src/A.hs", pgmfLine ++ moduleA), ("src/A.curly", moduleA)]
          before2 <- fileTree dir2
          out2 <- fails 1 dir2 ["migrate", "--to=gen"]
          assertBool out2 ("src/A.curly exists already" `isInfixOf` out2)
          fileTree dir2 >>= (@?= before2)
      , testCase "the switches of the build become -optF arguments, and come back" $ do
          dir <- package "migrate-switches" twoModules
          _ <- succeeds dir ["build", "-q", "--positions=header"]
          before <- fileTree dir
          _ <- succeeds dir ["migrate", "--to=pgmf"]
          a <- readFile (dir </> "src" </> "A.hs")
          assertBool a ("{-# OPTIONS_GHC -F -pgmF curly -optF --positions=header #-}\n" `isPrefixOf` a)
          back <- succeeds dir ["migrate", "--to=gen"]
          assertBool back ("run `curly build --positions=header`" `isInfixOf` back)
          fileTree dir >>= (@?= before)
      , testCase "the preprocessor line: other options stay, an ordinary Haskell file is not touched" $ do
          dir <- package "migrate-header"
            [ ("src/A.hs", "{-# OPTIONS_GHC -Wall #-}\n\n{-# OPTIONS_GHC -Wno-unused-imports -F -pgmF=curly -optF --no-lint=return-last #-}\n" ++ moduleA)
            , ("src/Plain.hs", "module Plain where\n\nplain :: Int\nplain = 1\n") ]
          out <- succeeds dir ["migrate", "--to=gen"]
          assertBool out ("run `curly build --no-lint=return-last`" `isInfixOf` out)
          assertBool out ("hs-source-dirs:      add gen; src still has Haskell modules" `isInfixOf` out)
          a <- readFile (dir </> "src" </> "A.curly")
          a @?= "{-# OPTIONS_GHC -Wall #-}\n\n{-# OPTIONS_GHC -Wno-unused-imports #-}\n" ++ moduleA
          files <- fileTree dir
          map fst files @?= ["gen/.curly-manifest", "gen/A.hs", "src/A.curly", "src/Plain.hs"]
      , testCase "files that pass different options to curly are not converted" $ do
          dir <- package "migrate-options"
            [ ("src/A.hs", pgmfLine ++ moduleA)
            , ("src/Sub/B.hs", "{-# OPTIONS_GHC -F -pgmF curly -optF --lint=off #-}\n" ++ moduleB) ]
          before <- fileTree dir
          out <- fails 1 dir ["migrate", "--to=gen"]
          assertBool out ("different options" `isInfixOf` out && "nothing was changed" `isInfixOf` out)
          fileTree dir >>= (@?= before)
      , testCase "a preprocessor line in another shape is reported and left alone" $ do
          dir <- package "migrate-shape" [("src/A.hs", "{-# OPTIONS_GHC -F\n   -pgmF curly #-}\n" ++ moduleA)]
          before <- fileTree dir
          out <- succeeds dir ["migrate", "--to=gen"]
          assertBool out ("src/A.hs: not converted" `isInfixOf` out && "nothing to do" `isInfixOf` out)
          fileTree dir >>= (@?= before)
      , testCase "a file that does not translate: converted, and the failed build is reported" $ do
          dir <- package "migrate-broken" [("src/A.hs", pgmfLine ++ broken)]
          out <- fails 1 dir ["migrate", "--to=gen"]
          assertBool out ("src/A.hs -> src/A.curly" `isInfixOf` out && "`curly build` failed" `isInfixOf` out)
          readFile (dir </> "src" </> "A.curly") >>= (@?= broken)
      , testCase "usage errors and --help" $ do
          dir <- package "migrate-usage" twoModules
          none <- fails 2 dir ["migrate"]
          assertBool none ("--to=pgmf or --to=gen" `isInfixOf` none)
          layout <- fails 2 dir ["migrate", "--to=stack"]
          assertBool layout ("unknown layout" `isInfixOf` layout)
          unknown <- fails 2 dir ["migrate", "--to=gen", "--frobnicate"]
          assertBool unknown ("unknown option --frobnicate" `isInfixOf` unknown)
          missing <- fails 2 dir ["migrate", "--to=gen", "nowhere"]
          assertBool missing ("source directory nowhere does not exist" `isInfixOf` missing)
          help <- succeeds dir ["migrate", "--help"]
          assertBool help ("usage: curly migrate --to=pgmf" `isPrefixOf` help)
          top <- succeeds dir ["--help"]
          assertBool top ("curly migrate" `isInfixOf` top)
      ]
  ]

-- The line `curly migrate` puts in front of a source.
pgmfLine :: String
pgmfLine = "{-# OPTIONS_GHC -F -pgmF curly #-}\n"

-- | A copy of the example package for the generated directory.
exampleCopy :: String -> IO FilePath
exampleCopy name = do
  dir <- package name []
  let from = ".." </> "examples" </> "gen-dir"
  files <- fileTree from
  mapM_ (\(f, content) -> write (dir </> f) content) [(f, c) | (f, c) <- files, not ("dist-newstyle/" `isPrefixOf` f)]
  pure dir

-- | Every file below a directory with its content, by path.
fileTree :: FilePath -> IO [(FilePath, String)]
fileTree root = sort <$> go ""
  where
    go rel = do
      names <- listDirectory (root </> rel)
      fmap concat $ mapM (\name -> do
        let path = if null rel then name else rel ++ "/" ++ name
        isDir <- doesDirectoryExist (root </> path)
        if isDir then go path else do
          content <- readFile (root </> path)
          length content `seq` pure [(path, content)]) names

-- A source the formatter changes, and what it makes of it.
messy, tidy :: String
messy = "module A\n\n\n\nexport fn a(x:Int):Int {\n      let y=x+1;\n  y*2\n}\n"
tidy = "module A\n\nexport fn a(x: Int): Int {\n  let y = x + 1\n  y * 2\n}\n"

-- | Like 'curly', with something on standard input.
curlyWith :: FilePath -> [String] -> String -> IO (ExitCode, String, String)
curlyWith dir args = runTimed 60 (proc "curly" args) { cwd = Just dir }

-- A source that names an action instead of running it, and what GHC says
-- about the use of the name (with the quotation marks of a terminal that
-- is not UTF-8).
letBind, ghcOutput :: String
letBind = "module Main\n\nlet main: IO<Unit> = do {\n  let line = getLine\n  putStrLn(line)\n}\n"
ghcOutput = unlines
  [ "[1 of 1] Compiling Main             ( gen/Main.hs, nothing )"
  , ""
  , "src/Main.curly:5:12: error: [GHC-83865]"
  , "    * Couldn't match expected type `String' with actual type `IO String'"
  , "  |"
  , "5 |   putStrLn(line)"
  , "  |            ^^^^"
  ]

-- | Wait, half a minute at most, until a condition holds.
waitFor :: IO Bool -> IO ()
waitFor condition = do
  r <- timeout 30000000 loop
  case r of
    Just () -> pure ()
    Nothing -> assertFailure "the expected change did not happen within 30 seconds"
  where
    loop = do
      ok <- condition
      if ok then pure () else threadDelay 100000 >> loop
