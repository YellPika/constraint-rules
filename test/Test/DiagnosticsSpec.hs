{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnicodeSyntax #-}

module Test.DiagnosticsSpec where

import Control.Exception (bracket)
import Data.Foldable (traverse_)
import System.Directory (createDirectory, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.Exit (ExitCode (..))
import System.IO (hClose, openTempFile)
import System.Process (readProcessWithExitCode)
import Test.Hspec (Spec, describe, it, shouldBe, shouldContain)

withTempDir ∷ (FilePath → IO a) → IO a
withTempDir = bracket acquire removeDirectoryRecursive
 where
  acquire ∷ IO FilePath
  acquire = do
    tmp ← getTemporaryDirectory
    (path, handle) ← openTempFile tmp "constraint-rules-test"
    hClose handle
    removeFile path
    createDirectory path
    pure path

compileFixture ∷ String → [(FilePath, String)] → IO (ExitCode, String, String)
compileFixture = compileFixtureWith []

compileFixtureWith ∷ [String] → String → [(FilePath, String)] → IO (ExitCode, String, String)
compileFixtureWith extra entryPoint modules = withTempDir \dir → do
  let out = dir ++ "/out"
  createDirectory out
  traverse_ (\(name, content) → writeFile (dir ++ "/" ++ name) content) modules
  let entry = dir ++ "/" ++ entryPoint
  readProcessWithExitCode
    "cabal"
    ( ["exec", "--", "ghc", "-package", "constraint-rules", "-Wall", "-fforce-recomp", "-outputdir", out, "-i" ++ dir]
        ++ extra
        ++ [entry]
    )
    ""

compileSource ∷ String → String → IO (ExitCode, String, String)
compileSource modName src = compileFixture (modName ++ ".hs") [(modName ++ ".hs", src)]

header ∷ String → String
header = headerWith []

headerWith ∷ [String] → String → String
headerWith pragmas modName =
  unlines
    ( pragmas
        ++ [ "{-# LANGUAGE AllowAmbiguousTypes #-}"
           , "{-# LANGUAGE DataKinds #-}"
           , "{-# LANGUAGE ExplicitNamespaces #-}"
           , "{-# LANGUAGE UnicodeSyntax #-}"
           , "{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}"
           , "{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}"
           , "module " ++ modName ++ " where"
           , "import Data.Constraint (Dict (..))"
           , "import Data.Constraint.Rule"
           , "import Data.Constraint.Rule.TH (spec)"
           ]
    )

spec ∷ Spec
spec = do
  describe "malformed rule diagnostics" do
    it "rejects a Simpl rule whose goal is not an equality" do
      let modName = "BadSimplGoal"
          src =
            headerWith ["{-# LANGUAGE TemplateHaskell #-}"] modName
              ++ unlines
                [ "badRule ∷ Dict (Eq a)"
                , "badRule = undefined"
                , "use ∷ (); use = withSimpl $(spec 'badRule) ()"
                ]
      (code, out, err) ← compileSource modName src
      code `shouldBe` ExitFailure 1
      (out ++ err) `shouldContain` "invalid Simpl goal"

    it "rejects a rule with variables that cannot be inferred by matching" do
      let modName = "UninferrableRule"
          src =
            headerWith ["{-# LANGUAGE TemplateHaskell #-}"] modName
              ++ unlines
                [ "badRule ∷ Dict (a ~ b)"
                , "badRule = undefined"
                , "use ∷ (); use = withSimpl $(spec 'badRule) ()"
                ]
      (code, out, err) ← compileSource modName src
      code `shouldBe` ExitFailure 1
      (out ++ err) `shouldContain` "type variables that cannot be inferred by matching the rule"

    it "rejects a Use constraint with a mismatched type argument" do
      let modName = "MismatchedArg"
          src =
            header modName
              ++ unlines
                [ "use ∷ Use 'Intro ('RuleSpec ('RuleName \"Data.Constraint.Rule.Nat\" \"plusNat\") ('RuleArg Int ': '[])) ⇒ ()"
                , "use = ()"
                ]
      (code, out, err) ← compileSource modName src
      code `shouldBe` ExitFailure 1
      (out ++ err) `shouldContain` "Malformatted Use constraint"

    it "warns about and skips malformed default rules from imported modules" do
      let badModule = "BadDefaultRule"
          badSrc =
            header badModule
              ++ unlines
                [ "{-# ANN badRule Simpl #-}"
                , "badRule ∷ Dict (Eq a)"
                , "badRule = undefined"
                ]
          useModule = "UseBadDefaultRule"
          useSrc =
            header useModule
              ++ unlines
                [ "import " ++ badModule ++ " (badRule)"
                , "import Data.Constraint.Rule.Trace (withTrace)"
                , "use ∷ (); use = withTrace @\"Annotations\" (badRule @Int `seq` ())"
                ]
      (code, out, err) ←
        compileFixture
          (useModule ++ ".hs")
          [(badModule ++ ".hs", badSrc), (useModule ++ ".hs", useSrc)]
      code `shouldBe` ExitSuccess
      (out ++ err) `shouldContain` "Ignoring this default rule while compiling"

    it "does not apply minusNat without its premise" do
      let modName = "MinusWithoutPremise"
          src =
            header modName
              ++ unlines
                [ "import Data.Proxy (Proxy (..))"
                , "import GHC.TypeNats (KnownNat, natVal, type (-))"
                , "import Numeric.Natural (Natural)"
                , "natMinus ∷ ∀ x. KnownNat x ⇒ Natural"
                , "natMinus = natVal (Proxy @(x - 3))"
                ]
      (code, out, err) ←
        compileFixtureWith
          ["-fno-defer-type-errors"]
          (modName ++ ".hs")
          [(modName ++ ".hs", src)]
      code `shouldBe` ExitFailure 1
      (out ++ err) `shouldContain` "KnownNat (x - 3)"

    it "reports an Ignore constraint naming an unknown module" do
      let modName = "UnknownIgnore"
          src =
            header modName
              ++ unlines
                [ "import Data.Proxy (Proxy (..))"
                , "use ∷ (); use = ignoreIntro (Proxy @('RuleName \"NoSuchModule\" \"noSuchRule\")) ()"
                ]
      (code, out, err) ← compileSource modName src
      code `shouldBe` ExitFailure 1
      (out ++ err) `shouldContain` "Could not find a module named"
