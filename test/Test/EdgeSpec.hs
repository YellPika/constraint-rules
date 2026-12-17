{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}

module Test.EdgeSpec where

import Control.Exception (evaluate)
import Control.Exception.Base (TypeError)
import Data.Constraint (Dict (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldThrow)
import Test.Util (exc)

import Test.EdgeDefs

spec ∷ Spec
spec = do
  describe "chainForward" do
    it "matches a closed rule pattern directly" do
      case chainForward of
        Dict → () `shouldBe` ()

  describe "defaultPlusCommutes" do
    it "terminates a self-matching simplification rule via the cache" do
      case defaultPlusCommutes @2 @3 of
        Dict → () `shouldBe` ()

  describe "explicitBeatsDefault" do
    it "prefers an explicitly requested Intro rule over a default one" do
      explicitBeatsDefault @5 `shouldBe` 10

  describe "noSimplSuppressed" do
    it "does not apply a default Simpl rule under NoSimpl" do
      evaluate (noSimplSuppressed @A @A `seq` ()) `shouldThrow` exc @TypeError

  describe "ignoreSimplDefault" do
    it "does not apply a default Simpl rule under ignoreSimpl" do
      evaluate (ignoreSimplDefault @A @A `seq` ()) `shouldThrow` exc @TypeError

  describe "ignoreIntroDefault" do
    it "does not apply a default Intro rule under ignoreIntro" do
      evaluate (ignoreIntroDefault @3 `seq` ()) `shouldThrow` exc @TypeError

  describe "givenRewrite" do
    it "rewrites a given class constraint when no wanteds are pending" do
      evaluate (givenRewrite `seq` ()) `shouldReturn` ()
