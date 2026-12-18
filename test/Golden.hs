{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnicodeSyntax #-}

-- | Golden tests.
--
-- Every fixture is an ordinary Haskell source file, or a directory of them,
-- under @test\/golden\/input@, and every fixture has a golden file under
-- @test\/golden\/expected@ recording what the compiler said about it and, for
-- 'Run' fixtures, what the compiled program printed.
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

import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (dropExtension, takeBaseName, takeDirectory, takeFileName, (<.>), (</>))
import System.IO (Handle)
import System.Process (StdStream (CreatePipe), createProcess, proc, std_err, std_out, waitForProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit (testCase)

-- | How a fixture is exercised.
data Mode
  = -- | Only compile; the golden records the diagnostics.
    Compile
  | -- | Compile and run @main@; the golden additionally records what the
    -- program printed, which is how the evidence that a rule produced is
    -- checked.
    Run
  deriving (Eq, Show)

-- | A golden fixture.
data Fixture = Fixture
  { fixtureName ∷ String
  , fixtureMode ∷ Mode
  , fixtureInput ∷ FilePath
  -- ^ A @.hs@ file, or a directory of them with an entry point named after
  -- the directory, so that a fixture can be more than one module.
  }

-- | The golden test tree.
goldenTests ∷ IO TestTree
goldenTests = do
  assertPackageRoot
  accept ← (== Just "1") <$> lookupEnv "ACCEPT_GOLDENS"
  pure (testGroup "golden" (fmap (goldenFixture accept) fixtures))

-- | The fixtures that are checked.
fixtures ∷ [Fixture]
fixtures =
  [ Fixture "Intro" Run "test/golden/input/Intro.hs"
  , Fixture "Nat" Run "test/golden/input/Nat.hs"
  , Fixture "Bool" Run "test/golden/input/Bool.hs"
  , Fixture "Symbol" Run "test/golden/input/Symbol.hs"
  , Fixture "Simpl" Run "test/golden/input/Simpl.hs"
  , Fixture "Edge" Run "test/golden/input/Edge"
  , Fixture "Deriv" Run "test/golden/input/Deriv"
  , Fixture "Imports" Run "test/golden/input/Imports"
  , Fixture "Malformed" Compile "test/golden/input/Malformed.hs"
  , Fixture "MalformedDefault" Compile "test/golden/input/MalformedDefault"
  , Fixture "Deferred" Compile "test/golden/input/Deferred.hs"
  ]

-- | One fixture as a test: compare its output with its golden file, or rewrite
-- the golden file when accepting.
goldenFixture ∷ Bool → Fixture → TestTree
goldenFixture accept fx
  | accept = testCase (fixtureName fx ++ " (accept)") (produce >>= B.writeFile (goldenPath fx))
  | otherwise = goldenVsString (fixtureName fx) (goldenPath fx) (BL.fromStrict <$> produce)
 where
  produce ∷ IO ByteString
  produce = runFixture fx

goldenPath ∷ Fixture → FilePath
goldenPath fx = "test/golden/expected" </> fixtureName fx <.> ".out"

-- | Compile a fixture, run it when asked to, and assemble the golden file's
-- contents.
runFixture ∷ Fixture → IO ByteString
runFixture fx = do
  dir ← fmap (</> fixtureName fx) buildRoot
  -- Compile from scratch: warnings, which the goldens record, are only
  -- reported for modules that are actually recompiled.
  exists ← doesDirectoryExist dir
  when exists (removeDirectoryRecursive dir)
  createDirectoryIfMissing True dir
  isDir ← doesDirectoryExist (fixtureInput fx)
  entry ← entryPoint isDir (fixtureInput fx)
  (code, stdOut, stdErr) ← ghc (compileArgs dir fx isDir entry)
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

-- | The arguments for compiling a fixture. Everything that describes what the
-- fixture is supposed to check belongs in the fixture itself, as an
-- @OPTIONS_GHC@ pragma; these only say where to find the fixture and where to
-- put the result.
compileArgs ∷ FilePath → Fixture → Bool → FilePath → [String]
compileArgs dir fx isDir entry =
  concat
    [ ["-v0", "-package", "constraint-rules"]
    , ["-i" ++ p | p ← includeDirs isDir entry]
    , ["-fforce-recomp", "-outputdir", dir]
    , case fixtureMode fx of
        -- A fixture with no @main@ is compiled and not linked, which is what GHC
        -- does on its own. Code generation stays on because @-fno-code@ hides a
        -- malformed default rule imported from another module, which the
        -- MalformedDefault fixture records.
        Compile → []
        Run → ["-main-is", mainModule entry, "-o", dir </> programName]
    , [entry]
    ]

-- | The directories to search for the fixture's modules: the helpers, and for a
-- directory fixture its own directory, so that its modules find each other and
-- no other fixture's.
includeDirs ∷ Bool → FilePath → [FilePath]
includeDirs isDir entry = supportDir : [takeDirectory entry | isDir]

-- | The directory holding the helpers that fixtures import.
supportDir ∷ FilePath
supportDir = "test/golden/support"

-- | The name GHC is asked to build for a 'Run' fixture.
programName ∷ FilePath
programName = "fixture"

-- | The module that provides @main@, which is the module GHC gives to the
-- fixture's entry file: named after its base name.
mainModule ∷ FilePath → String
mainModule entry = dropExtension (takeFileName entry)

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

-- | The file to hand to GHC, which is the fixture itself or its entry point.
--
-- Only the entry point is given to GHC: the other modules of a directory
-- fixture are found on the search path, as they would be in a package, which
-- is what makes the plugin report rules imported from them at their
-- declaration site.
entryPoint ∷ Bool → FilePath → IO FilePath
entryPoint isDir path
  | not isDir = pure path
  | otherwise = do
      let entry = path </> takeBaseName path <.> "hs"
      exists ← doesFileExist entry
      unless exists (ioError (userError ("Golden.hs: no entry point " ++ entry)))
      pure entry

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

-- | The directory holding GHC's intermediate output, kept away from the
-- fixtures and their goldens.
buildRoot ∷ IO FilePath
buildRoot = fmap (</> "constraint-rules-golden") getTemporaryDirectory

-- | Refuse to run from anywhere but the package root, because goldens record
-- paths relative to it.
assertPackageRoot ∷ IO ()
assertPackageRoot = do
  here ← doesDirectoryExist "test/golden/input"
  unless
    here
    ( ioError
        ( userError
            "Golden.hs: not running from the package root; run the tests with `cabal test`."
        )
    )
