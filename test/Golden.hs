{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UnicodeSyntax #-}

-- | Golden tests.
--
-- Fixtures are grouped under @test\/golden/<group>@, and every fixture is one
-- directory @test\/golden/<group>/<fixture>@ holding the fixture's Haskell
-- source file and a golden file recording what the compiler said about it and,
-- for 'Run' fixtures, what the compiled program printed. The fixture directories
-- are the fixture list; a fixture is a 'Run' fixture when its source has a
-- @main = print@ definition and a 'Compile' fixture otherwise.
--
-- A @Run@ fixture is also built with the plugin's @OPTIONS_GHC@ pragma
-- stripped, and a fixture that prints the same thing with and without the rules
-- fails unless the program fails with a deferred type error in both builds.
--
-- The suite runs two fixtures at a time by default; pass @-j@ to Tasty (for
-- example @cabal test --test-options='-j4'@) to override the thread count.
--
-- The suite can be run from any directory: it changes to the package root,
-- which is recorded when this module is compiled, because the fixtures live
-- there and the goldens record paths relative to it.
--
-- Run with @ACCEPT_GOLDENS=1 cabal test@ to rewrite the golden files from the
-- current output; review the diff before committing it.
module Golden (goldenTests) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, throwIO, try)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.FileEmbed (makeRelativeToLocationPredicate)
import Data.List (sort)
import Data.Maybe (isNothing)
import Language.Haskell.TH.Syntax (lift)

import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getTemporaryDirectory, listDirectory, removeDirectoryRecursive, removeFile, setCurrentDirectory)
import System.Environment (lookupEnv, setEnv)
import System.Exit (ExitCode (..))
import System.FilePath (normalise, takeExtension, (<.>), (</>))
import System.IO (Handle, hClose, openTempFile)
import System.Process (StdStream (CreatePipe), proc, std_err, std_out, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit (assertFailure, testCase)

-- | How a fixture is exercised.
data Mode
  = -- | Only compile; the golden records the diagnostics.
    Compile
  | -- | Compile and run @main@; the golden additionally records what the
    -- program printed, which is how the evidence that a rule produced is
    -- checked.
    Run
  deriving (Eq, Show)

-- | A golden fixture, which is the directory of the same name under
-- @test\/golden@.
data Fixture = Fixture
  { fixtureGroup ∷ String
  , fixtureName ∷ String
  , fixtureMode ∷ Mode
  }

-- | The golden test tree.
goldenTests ∷ IO TestTree
goldenTests = do
  enterPackageRoot
  accept ← (== Just "1") <$> lookupEnv "ACCEPT_GOLDENS"
  fixtures ← discoverFixtures accept
  root ← uniqueBuildRoot
  prepareGhc root
  pure (testGroup "golden" (fmap (goldenFixture accept root) fixtures))

-- | One fixture as a test: compare its output with its golden file, or rewrite
-- the golden file when accepting.
goldenFixture ∷ Bool → FilePath → Fixture → TestTree
goldenFixture accept root fx
  | accept = testCase (fixtureId fx ++ " (accept)") (produce >>= B.writeFile (goldenPath fx))
  | otherwise = goldenVsString (fixtureId fx) (goldenPath fx) (BL.fromStrict <$> produce)
 where
  produce ∷ IO ByteString
  produce = do
    golden ← runFixture root WithPlugin fx
    assertRulesIndependent root fx golden
    pure golden

-- | The fixture's qualified name, which is also its test name.
fixtureId ∷ Fixture → String
fixtureId fx = fixtureGroup fx ++ "/" ++ fixtureName fx

-- | The directory holding a fixture's source and golden files.
fixtureDir ∷ Fixture → FilePath
fixtureDir fx = "test/golden" </> fixtureGroup fx </> fixtureName fx

-- | The input file of a fixture.
fixtureInput ∷ Fixture → FilePath
fixtureInput fx = fixtureDir fx </> fixtureName fx <.> "hs"

goldenPath ∷ Fixture → FilePath
goldenPath fx = fixtureDir fx </> fixtureName fx <.> "out"

-- | Whether to build a fixture with the plugin's @OPTIONS_GHC@ pragma, or with
-- it stripped from a copy of the source.
data Variant
  = WithPlugin
  | WithoutPlugin
  deriving (Eq, Show)

-- | Check that what a @Run@ fixture prints depends on the rules: the program
-- must print something different once the plugin is switched off, unless both
-- builds fail with a deferred type error, which is what a fixture expecting an
-- unsolved or suppressed constraint does. Without this, a fixture that a rule
-- has no part in looks exactly like one that a rule fixes.
assertRulesIndependent ∷ FilePath → Fixture → ByteString → IO ()
assertRulesIndependent root fx with = case fixtureMode fx of
  Compile → pure ()
  Run → do
    without ← programOutput <$> runFixture root WithoutPlugin fx
    if independent (programOutput with) without
      then pure ()
      else
        assertFailure
          ( fixtureId fx
              ++ " prints the same thing with and without the rules"
          )

-- | Compile a fixture, run it when asked to, and assemble the golden file's
-- contents.
runFixture ∷ FilePath → Variant → Fixture → IO ByteString
runFixture root variant fx = do
  let dir = root </> variantDir variant fx
  -- Compile from scratch: warnings, which the goldens record, are only
  -- reported for modules that are actually recompiled.
  exists ← doesDirectoryExist dir
  when exists (removeDirectoryRecursive dir)
  createDirectoryIfMissing True dir
  entry ← fixtureSource variant dir fx
  (code, stdOut, stdErr) ← ghc (compileArgs dir fx entry)
  let diagnostics = section "diagnostics" (stdOut <> stdErr) <> exitSection "ghc" code
  case fixtureMode fx of
    Compile → pure (normalize dir diagnostics)
    Run → do
      let exe = dir </> programName
      built ← doesFileExist exe
      unless
        (code == ExitSuccess && built)
        ( ioError
            ( userError
                ( fixtureId fx
                    ++ " did not compile (GHC exit "
                    ++ show code
                    ++ "):\n"
                    ++ BC.unpack (normalize dir diagnostics)
                )
            )
        )
      (pCode, pOut, pErr) ← runProcess exe []
      let program = section "program" (pOut <> pErr) <> exitSection "program" pCode
      pure (normalize dir (diagnostics <> program))

-- | Where a fixture is built for the given variant.
variantDir ∷ Variant → Fixture → FilePath
variantDir WithPlugin fx = fixtureGroup fx ++ "-" ++ fixtureName fx
variantDir WithoutPlugin fx = fixtureGroup fx ++ "-" ++ fixtureName fx ++ "-without-plugin"

-- | The source to hand GHC: the fixture itself, or for 'WithoutPlugin' a copy
-- of it with the plugin's @OPTIONS_GHC@ pragma removed. Stripping the pragma
-- rather than passing a flag is the only way to switch the plugin off, because
-- a pragma in the module itself outranks the command line.
fixtureSource ∷ Variant → FilePath → Fixture → IO FilePath
fixtureSource WithPlugin _ fx = pure (fixtureInput fx)
fixtureSource WithoutPlugin dir fx = do
  let dest = dir </> "src" </> fixtureName fx <.> "hs"
  createDirectoryIfMissing True (dir </> "src")
  B.readFile (fixtureInput fx) >>= B.writeFile dest . stripPluginOption
  pure dest

-- | Drop the lines that load the plugin.
stripPluginOption ∷ ByteString → ByteString
stripPluginOption = BC.unlines . filter (not . BC.isInfixOf pluginOption) . BC.lines

-- | The @OPTIONS_GHC@ option that loads the plugin.
pluginOption ∷ ByteString
pluginOption = BC.pack "-fplugin=Data.Constraint.Rule.Plugin"

-- | The part of a golden file recording what the program printed and its exit
-- status.
programOutput ∷ ByteString → ByteString
programOutput body =
  case BC.breakSubstring programMarker body of
    (_, rest)
      | B.null rest → B.empty
      | otherwise → B.drop (B.length programMarker) rest
 where
  programMarker ∷ ByteString
  programMarker = BC.pack "=== program ===\n"

-- | Whether a fixture's program output differs between the two builds, or both
-- builds report a deferred type error.
independent ∷ ByteString → ByteString → Bool
independent with without =
  with /= without || BC.isInfixOf deferredTypeError with
 where
  deferredTypeError ∷ ByteString
  deferredTypeError = BC.pack "(deferred type error)"

-- | The arguments for compiling a fixture. Everything that describes what the
-- fixture is supposed to check belongs in the fixture itself, as an
-- @OPTIONS_GHC@ pragma; these only say where to put the result.
compileArgs ∷ FilePath → Fixture → FilePath → [String]
compileArgs dir fx entry =
  concat
    [ ["-v0", "-package", "constraint-rules"]
    , ["-fforce-recomp", "-outputdir", dir]
    , -- Auxiliary modules a fixture may carry alongside its source, for tests
      -- that need something imported (the plugin only collects rules from
      -- imported scope, for instance).
      ["-i" ++ fixtureDir fx]
    , case fixtureMode fx of
        -- A fixture with no @main@ is compiled and not linked, which is what GHC
        -- does on its own.
        Compile → []
        Run → ["-main-is", fixtureName fx, "-o", dir </> programName]
    , [entry]
    ]

-- | The name GHC is asked to build for a 'Run' fixture.
programName ∷ FilePath
programName = "fixture"

-- | Run the compiler driver with the given arguments.
ghc ∷ [String] → IO (ExitCode, ByteString, ByteString)
ghc args = do
  driver ← ghcDriver
  case driver of
    [] → ioError (userError "Golden.hs: empty compiler driver")
    (exe : pre) → runProcess exe (pre ++ args)

-- | Run a command, capturing its standard output and standard error.
--
-- The output is kept as bytes. Decoding it with the locale encoding would make
-- the goldens depend on that locale, because GHC's diagnostics are full of
-- non-ASCII characters.
--
-- The run is bounded by 'timeoutSeconds'. A plugin that loops — normalizing a
-- rule goal against a diverging type family, say — would otherwise hang the
-- suite until the CI job's own timeout takes the whole run down with it. A
-- timed-out run exits 101 with 'timeoutReport' in its output: a compile fixture
-- fails the golden comparison, and a run fixture fails as unbuilt.
runProcess ∷ FilePath → [String] → IO (ExitCode, ByteString, ByteString)
runProcess = runProcessWithin (Just timeoutSeconds)

-- | Run a command without a timeout, for setup work whose delay is not a
-- fixture failure.
runProcessUnbounded ∷ FilePath → [String] → IO (ExitCode, ByteString, ByteString)
runProcessUnbounded = runProcessWithin Nothing

-- | Run a command, optionally bounded by a timeout in seconds.
runProcessWithin ∷ Maybe Int → FilePath → [String] → IO (ExitCode, ByteString, ByteString)
runProcessWithin limit exe args = do
  timed ← traverse (\seconds → timeout (seconds * 1000000) runOnce) limit
  case timed of
    Nothing → runOnce
    Just Nothing → pure (ExitFailure 101, mempty, timeoutReport)
    Just (Just result) → pure result
 where
  runOnce = do
    withCreateProcess
      (proc exe args){std_out = CreatePipe, std_err = CreatePipe}
      \_ outH errH ph → case (outH, errH) of
        -- Both are @Just@ by the @CreatePipe@ request; the error branch only
        -- exists so the match is exhaustive.
        (Just outH', Just errH') → do
          -- Both pipes are drained at the same time: reading one to the end
          -- first would deadlock once the other pipe's buffer is full.
          outVar ← newEmptyMVar
          errVar ← newEmptyMVar
          _ ← forkIO (readHandle outH' >>= putMVar outVar)
          _ ← forkIO (readHandle errH' >>= putMVar errVar)
          code ← waitForProcess ph
          out ← joinReader =<< takeMVar outVar
          err ← joinReader =<< takeMVar errVar
          pure (code, out, err)
        _ → ioError (userError "Golden.hs: the fixture process has no piped output")

-- | How long, in seconds, a single compiler or program run may take before
-- the fixture is failed out. Compiling a fixture from scratch takes well
-- under a second, so this only ever catches a run that does not terminate.
timeoutSeconds ∷ Int
timeoutSeconds = 10

-- | The golden's contribution for a run that was killed for taking longer
-- than 'timeoutSeconds'.
timeoutReport ∷ ByteString
timeoutReport = BC.pack ("=== timed out after " ++ show timeoutSeconds ++ " seconds ===\n")

-- | Read a handle to the end, reporting a failure as a value. A reader that
-- throws must still fill its 'MVar', or joining the two readers would wait
-- forever instead of failing the test.
readHandle ∷ Handle → IO (Either SomeException ByteString)
readHandle h = try (B.hGetContents h)

-- | Recover what a reader thread produced, rethrowing its failure.
joinReader ∷ Either SomeException a → IO a
joinReader = either throwIO pure

-- | Make plain @ghc@ find @constraint-rules@.
--
-- If the test was started outside a package environment, ask @cabal exec@ for
-- its temporary environment file once, save a copy, and point every GHC
-- invocation at that copy. Doing this once rather than running @cabal exec@ for
-- every fixture avoids concurrent Cabal processes racing with one another.
prepareGhc ∷ FilePath → IO ()
prepareGhc root = do
  override ← lookupEnv "CONSTRAINT_RULES_GHC"
  packagePath ← lookupEnv "GHC_PACKAGE_PATH"
  ghcEnv ← lookupEnv "GHC_ENVIRONMENT"
  let inEnv =
        maybe False (not . null) packagePath
          || maybe False (not . null) ghcEnv
  when (isNothing override && not inEnv) $ do
    let saved = root </> "ghc.environment"
    (code, out, err) ←
      runProcessUnbounded
        "cabal"
        ["exec", "--", "sh", "-c", "cp \"$GHC_ENVIRONMENT\" \"$1\"", "sh", saved]
    case code of
      ExitSuccess → setEnv "GHC_ENVIRONMENT" saved
      ExitFailure n →
        ioError
          ( userError
              ( "Golden.hs: could not copy the cabal package environment (exit "
                  ++ show n
                  ++ "):\n"
                  ++ BC.unpack (out <> err)
              )
          )

-- | The compiler driver to invoke, as a program and its leading arguments.
--
-- @prepareGhc@ points plain @ghc@ at the package environment. Override with
-- @CONSTRAINT_RULES_GHC@.
ghcDriver ∷ IO [String]
ghcDriver = do
  override ← lookupEnv "CONSTRAINT_RULES_GHC"
  pure (maybe ["ghc"] words override)

-- | A labeled section of a golden file.
section ∷ String → ByteString → ByteString
section title body = BC.pack ("=== " ++ title ++ " ===\n") <> body

-- | A section recording an exit code.
exitSection ∷ String → ExitCode → ByteString
exitSection title = \case
  ExitSuccess → BC.pack ("=== " ++ title ++ " exit === 0\n")
  ExitFailure n → BC.pack ("=== " ++ title ++ " exit === " ++ show n ++ "\n")

-- | Make output independent of the machine and of the build directory: drop
-- the build driver's own messages, normalize line endings, and hide the path
-- of the temporary directory everything is built in. This all works on bytes,
-- so the compiler's text is preserved exactly.
normalize ∷ FilePath → ByteString → ByteString
normalize dir =
  BC.unlines
    . filter (not . noise)
    . BC.lines
    . B.filter (/= 13) -- strip carriage returns, so line endings are LF
    . substitute (BC.pack dir) (BC.pack "<build>")
 where
  noise ∷ ByteString → Bool
  noise line = any (`BC.isPrefixOf` line) cabalNoise

-- | Messages printed by the build driver rather than by the compiler.
cabalNoise ∷ [ByteString]
cabalNoise = BC.pack <$> ["Configuration is affected by", "Loaded package environment from"]

-- | Replace every occurrence of @from@ with @to@. @from@ must not be empty.
substitute ∷ ByteString → ByteString → ByteString → ByteString
substitute from to body = case BC.breakSubstring from body of
  (_, rest) | B.null rest → body
  (before, rest) → before <> to <> substitute from to (B.drop (B.length from) rest)

-- | A fresh directory for this run's build output, so that concurrent test
-- runs on one machine do not delete each other's directories. The path is
-- allocated with 'openTempFile' and then replaced by a directory.
uniqueBuildRoot ∷ IO FilePath
uniqueBuildRoot = do
  tmp ← getTemporaryDirectory
  (path, handle) ← openTempFile tmp "constraint-rules-golden"
  hClose handle
  removeFile path
  createDirectoryIfMissing True path
  pure path

-- | Read the fixture groups under @test\/golden@ and validate that every
-- fixture directory contains exactly its source and golden files, so that an
-- incomplete fixture cannot be checked by accident. A fixture is a 'Run' fixture
-- when its source defines @main = print@.
discoverFixtures ∷ Bool → IO [Fixture]
discoverFixtures accept = do
  groups ← sort <$> listDirectory "test/golden"
  concat <$> traverse (discoverGroup accept) groups
 where
  discoverGroup ∷ Bool → String → IO [Fixture]
  discoverGroup accepting group = do
    let groupDir = "test/golden" </> group
    isDir ← doesDirectoryExist groupDir
    unless
      isDir
      (ioError (userError ("Golden.hs: " ++ groupDir ++ " is not a fixture group directory")))
    names ← sort <$> listDirectory groupDir
    when
      (null names)
      (ioError (userError ("Golden.hs: empty fixture group " ++ groupDir)))
    traverse (discoverFixture accepting groupDir group) names

  discoverFixture ∷ Bool → FilePath → String → String → IO Fixture
  discoverFixture accepting groupDir group name = do
    let dir = groupDir </> name
        source = name <.> "hs"
        golden = name <.> "out"
        qualifiedName = group ++ "/" ++ name
    isDir ← doesDirectoryExist dir
    unless
      isDir
      (ioError (userError ("Golden.hs: " ++ dir ++ " is not a fixture directory")))
    contents ← listDirectory dir
    -- Alongside the source and golden, a fixture directory may carry extra
    -- modules, made importable by @compileArgs@; anything else is a mistake.
    let unexpected = filter (\f → notElem f [source, golden] && takeExtension f /= ".hs") contents
    unless
      (null unexpected)
      ( ioError
          ( userError
              ("Golden.hs: unexpected files in " ++ dir ++ ": " ++ show unexpected)
          )
      )
    unless
      (source `elem` contents)
      (ioError (userError ("Golden.hs: missing fixture source " ++ dir </> source)))
    unless
      (accepting || golden `elem` contents)
      (ioError (userError ("Golden.hs: missing golden file " ++ qualifiedName ++ " at " ++ dir </> golden)))
    src ← B.readFile (dir </> source)
    unless
      (BC.isInfixOf pluginOption src)
      ( ioError
          ( userError
              ( "Golden.hs: fixture "
                  ++ qualifiedName
                  ++ " does not load the constraint-rules plugin"
              )
          )
      )
    let mode = if BC.isInfixOf (BC.pack "main = print") src then Run else Compile
    pure (Fixture group name mode)

-- | Run from the package root, since the fixtures live there and the goldens
-- record paths relative to it.
enterPackageRoot ∷ IO ()
enterPackageRoot = do
  setCurrentDirectory packageRoot
  here ← doesDirectoryExist "test/golden"
  unless
    here
    ( ioError
        ( userError
            ("Golden.hs: no fixtures in " ++ packageRoot ++ "; was this test suite built elsewhere?")
        )
    )

-- | The directory holding @constraint-rules.cabal@, found where this module was
-- compiled. Every path the suite uses is resolved from it, which is what lets
-- the test executable run from any directory.
packageRoot ∷ FilePath
packageRoot =
  $( do
       root ← makeRelativeToLocationPredicate ((== ".cabal") . takeExtension) "."
       lift (normalise root)
   )
