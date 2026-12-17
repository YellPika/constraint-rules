{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}

module Test.DerivSpec where

import Control.Exception (evaluate)
import Control.Exception.Base (TypeError)
import Test.Hspec (Spec, describe, it, shouldBe, shouldThrow)
import Test.Util (exc)

import Test.DerivDefs
import Test.DerivRules (otherVal, targetVal)

spec ∷ Spec
spec = do
  describe "explicitWanteds" do
    it "derives a given that solves a wanted constraint" do
      explicitWanteds @Int `shouldBe` targetVal @Int

  describe "noWanteds" do
    it "type checks when there are no wanted constraints" do
      noWanteds @Int `shouldBe` ()

  describe "defaultWanteds" do
    it "applies an annotated Deriv rule by default" do
      defaultWanteds @Int `shouldBe` targetVal @Int

  describe "multipleDefaults" do
    it "applies multiple default Deriv rules" do
      multipleDefaults @Int `shouldBe` (targetVal @Int, otherVal @Int)

  describe "suppressed" do
    it "does not apply a default Deriv rule under NoDeriv" do
      evaluate (suppressed @Int) `shouldThrow` exc @TypeError

  describe "explicitUnderIgnoreDeriv" do
    it "still applies an explicit Deriv rule under ignoreDeriv (which cannot suppress Deriv rules locally)" do
      explicitUnderIgnoreDeriv @Int `shouldBe` targetVal @Int

  describe "explicitUnderNoDeriv" do
    it "still applies an explicitly requested Deriv rule under NoDeriv" do
      explicitUnderNoDeriv @Int `shouldBe` targetVal @Int
