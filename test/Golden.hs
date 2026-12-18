{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnicodeSyntax #-}

-- | Golden tests.
--
-- Every fixture is one directory under @test\/golden@, holding the fixture's
-- Haskell source file and a golden file recording what the compiler said about
-- it and, for 'Run' fixtures, what the compiled program printed.
--
-- A @Run@ fixture is also built with the plugin's @OPTIONS_GHC@ pragma
-- stripped, and a case that prints the same value with and without the rules
-- (other than @TypeError@) fails the fixture.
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
import Data.Foldable (traverse_)
import Data.List (intercalate, sort)
import Data.Maybe (mapMaybe)

import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getTemporaryDirectory, listDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (dropExtension, takeExtension, (<.>), (</>))
import System.IO (Handle, hClose, openTempFile)
import System.Process (StdStream (CreatePipe), createProcess, proc, std_err, std_out, waitForProcess)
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
  { fixtureName ∷ String
  , fixtureMode ∷ Mode
  }

-- | The golden test tree.
goldenTests ∷ IO TestTree
goldenTests = do
  assertPackageRoot
  accept ← (== Just "1") <$> lookupEnv "ACCEPT_GOLDENS"
  assertFixtures accept
  root ← uniqueBuildRoot
  pure (testGroup "golden" (fmap (goldenFixture accept root) fixtures))

-- | The fixtures that are checked.
fixtures ∷ [Fixture]
fixtures =
  [ Fixture "Intro" Run
  , Fixture "Nat" Run
  , Fixture "Bool" Run
  , Fixture "Symbol" Run
  , Fixture "Simpl" Run
  , Fixture "Edge" Run
  , Fixture "Deriv" Run
  , Fixture "ImportsWithRule" Run
  , Fixture "ImportsWithoutRule" Run
  , Fixture "Malformed" Compile
  , Fixture "Deferred" Compile
  ]

-- | One fixture as a test: compare its output with its golden file, or rewrite
-- the golden file when accepting.
goldenFixture ∷ Bool → FilePath → Fixture → TestTree
goldenFixture accept root fx
  | accept = testCase (fixtureName fx ++ " (accept)") (produce >>= B.writeFile (goldenPath fx))
  | otherwise = goldenVsString (fixtureName fx) (goldenPath fx) (BL.fromStrict <$> produce)
 where
  produce ∷ IO ByteString
  produce = do
    golden ← runFixture root WithPlugin fx
    assertRulesIndependent root fx golden
    pure golden

-- | The directory holding a fixture's source and golden files.
fixtureDir ∷ Fixture → FilePath
fixtureDir fx = "test/golden" </> fixtureName fx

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

-- | Check that what a @Run@ fixture prints depends on the rules: every case it
-- prints either reports an unsolved constraint, which is what the fixture wants
-- GHC to leave it with, or prints something else once the plugin is switched
-- off. Without this, a case that a rule has no part in looks exactly like a case
-- that a rule fixes.
assertRulesIndependent ∷ FilePath → Fixture → ByteString → IO ()
assertRulesIndependent root fx with = case fixtureMode fx of
  Compile → pure ()
  Run → do
    without ← programCases <$> runFixture root WithoutPlugin fx
    case independent (programCases with) without of
      [] → pure ()
      bad →
        assertFailure
          ( fixtureName fx
              ++ " prints the same thing with and without the rules: "
              ++ intercalate ", " [BC.unpack k ++ " = " ++ BC.unpack v | (k, v) ← bad]
          )

-- | Compile a fixture, run it when asked to, and assemble the golden file's
-- contents.
runFixture ∷ FilePath → Variant → Fixture → IO ByteString
runFixture root variant fx = do
  let dir = root </> variantDir variant (fixtureName fx)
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
        built
        ( ioError
            ( userError
                ( fixtureName fx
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
variantDir ∷ Variant → String → FilePath
variantDir WithPlugin name = name
variantDir WithoutPlugin name = name ++ "-without-plugin"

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

-- | The @name: value@ lines that a fixture's program printed, which are the
-- ones between the program markers. Cases printed after a crash are missing,
-- which counts as a difference rather than a match.
programCases ∷ ByteString → [(ByteString, ByteString)]
programCases = mapMaybe field . programLines
 where
  programLines ∷ ByteString → [ByteString]
  programLines = go . BC.lines
   where
    go [] = []
    go (line : rest)
      | line == programMarker = inside rest
      | otherwise = go rest
    inside ∷ [ByteString] → [ByteString]
    inside [] = []
    inside (line : rest)
      | "=== " `BC.isPrefixOf` line = []
      | otherwise = line : inside rest
  field ∷ ByteString → Maybe (ByteString, ByteString)
  field line
    | ": " `BC.isPrefixOf` after = Just (before, B.drop 2 after)
    | otherwise = Nothing
   where
    (before, after) = BC.break (== ':') line
  programMarker ∷ ByteString
  programMarker = BC.pack "=== program ==="

-- | The cases that print the same value with and without the rules, excepting
-- the ones that report an unsolved constraint: those are cases where the fixture
-- wants the rule suppressed or knows the constraint to be unsolvable, so they
-- are meant to print @TypeError@ either way.
independent ∷ [(ByteString, ByteString)] → [(ByteString, ByteString)] → [(ByteString, ByteString)]
independent with without =
  [ (name, value)
  | (name, value) ← with
  , value /= typeError
  , lookup name without == Just value
  ]
 where
  typeError ∷ ByteString
  typeError = BC.pack "TypeError"

-- | The arguments for compiling a fixture. Everything that describes what the
-- fixture is supposed to check belongs in the fixture itself, as an
-- @OPTIONS_GHC@ pragma; these only say where to put the result.
compileArgs ∷ FilePath → Fixture → FilePath → [String]
compileArgs dir fx entry =
  concat
    [ ["-v0", "-package", "constraint-rules"]
    , ["-fforce-recomp", "-outputdir", dir]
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
runProcess ∷ FilePath → [String] → IO (ExitCode, ByteString, ByteString)
runProcess exe args = do
  (_, Just outH, Just errH, ph) ← createProcess (proc exe args){std_out = CreatePipe, std_err = CreatePipe}
  -- Both pipes are drained at the same time: reading one to the end first
  -- would deadlock once the other pipe's buffer is full.
  outVar ← newEmptyMVar
  errVar ← newEmptyMVar
  _ ← forkIO (readHandle outH >>= putMVar outVar)
  _ ← forkIO (readHandle errH >>= putMVar errVar)
  code ← waitForProcess ph
  out ← joinReader =<< takeMVar outVar
  err ← joinReader =<< takeMVar errVar
  pure (code, out, err)

-- | Read a handle to the end, reporting a failure as a value. A reader that
-- throws must still fill its 'MVar', or joining the two readers would wait
-- forever instead of failing the test.
readHandle ∷ Handle → IO (Either SomeException ByteString)
readHandle h = try (B.hGetContents h)

-- | Recover what a reader thread produced, rethrowing its failure.
joinReader ∷ Either SomeException a → IO a
joinReader = either throwIO pure

-- | The compiler driver to invoke, as a program and its leading arguments.
--
-- @cabal test@ runs the test suite inside a package environment, so a plain
-- @ghc@ on the path finds @constraint-rules@; outside of one, go through
-- @cabal exec@. Override with @CONSTRAINT_RULES_GHC@.
ghcDriver ∷ IO [String]
ghcDriver = do
  override ← lookupEnv "CONSTRAINT_RULES_GHC"
  insideEnv ← maybe False (not . null) <$> lookupEnv "GHC_PACKAGE_PATH"
  pure (maybe (words (if insideEnv then "ghc" else "cabal exec -- ghc")) words override)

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
substitute from to body = case B.elemIndices (B.head from) body of
  [] → body
  (i : _) →
    let (before, rest) = B.splitAt i body
     in if from `B.isPrefixOf` rest
          then before <> to <> substitute from to (B.drop (B.length from) rest)
          else before <> B.take 1 rest <> substitute from to (B.drop 1 rest)

-- | A fresh directory for this run's build output, so that concurrent test
-- runs on one machine do not delete each other's directories. The name is
-- allocated with 'openTempFile' and then released as a file, to be used as a
-- directory.
uniqueBuildRoot ∷ IO FilePath
uniqueBuildRoot = do
  tmp ← getTemporaryDirectory
  (path, handle) ← openTempFile tmp "constraint-rules-golden"
  hClose handle
  removeFile path
  pure path

-- | Refuse to run unless each fixture has its own directory containing exactly
-- its source and golden files, and the directories and the 'fixtures' list
-- name the same set, so that a fixture cannot be added or left behind without
-- being checked.
assertFixtures ∷ Bool → IO ()
assertFixtures accept = do
  dirs ← listDirectory "test/golden"
  let declared = map fixtureName fixtures
  unless
    (sort dirs == sort declared)
    ( ioError
        ( userError
            ( "Golden.hs: fixture directories and fixtures disagree: "
                ++ show (missingBoth (sort dirs) (sort declared))
            )
        )
    )
  traverse_ (assertFixtureContents accept) fixtures
 where
  assertFixtureContents ∷ Bool → Fixture → IO ()
  assertFixtureContents accepting fx = do
    contents ← listDirectory (fixtureDir fx)
    let source = fixtureName fx <.> "hs"
        golden = fixtureName fx <.> "out"
        unexpected = filter (`notElem` [source, golden]) contents
    unless
      (null unexpected)
      ( ioError
          ( userError
              ("Golden.hs: unexpected files in " ++ fixtureDir fx ++ ": " ++ show unexpected)
          )
      )
    unless
      (source `elem` contents)
      ( ioError
          ( userError
              ("Golden.hs: missing fixture source " ++ fixtureDir fx </> source)
          )
      )
    unless
      (accepting || golden `elem` contents)
      ( ioError
          ( userError
              ("Golden.hs: missing golden file " ++ fixtureDir fx </> golden)
          )
      )
  -- What is in one list but not the other, in both directions.
  missingBoth ∷ [String] → [String] → ([String], [String])
  missingBoth as bs = (filter (`notElem` bs) as, filter (`notElem` as) bs)

-- | Refuse to run from anywhere but the package root, because goldens record
-- paths relative to it.
assertPackageRoot ∷ IO ()
assertPackageRoot = do
  here ← doesDirectoryExist "test/golden"
  unless
    here
    ( ioError
        ( userError
            "Golden.hs: not running from the package root; run the tests with `cabal test`."
        )
    )
