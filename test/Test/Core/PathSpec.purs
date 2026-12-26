module Test.Core.PathSpec (spec) where

import Prelude

import Core.Path (PathProblem(..), validate)
import Data.Either (Either(..))
import Test.Fixture (boardOf)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

spec :: Spec Unit
spec = describe "Core.Path" do
  it "縦、横、斜めの経路を通す" do
    check [ at 0 0, at 0 1, at 1 1, at 2 0 ] `shouldEqual` Right [ "ぬ", "い", "ね", "ま" ]
  it "離れた駒を拒む" do
    check [ at 0 0, at 2 0 ] `shouldEqual` Left NotAdjacent
  it "同じ駒の再使用を拒む" do
    check [ at 0 0, at 0 1, at 0 0 ] `shouldEqual` Left SameTileTwice
  it "盤の外と空きマスを拒む" do
    check [ at 0 0, at (-1) 0 ] `shouldEqual` Left NoTile
    check [ at 1 1, at 1 2 ] `shouldEqual` Left NoTile
  it "短すぎる経路と長すぎる経路を拒む" do
    check [ at 0 0 ] `shouldEqual` Left TooShort
    check [] `shouldEqual` Left TooShort
    check [ at 0 0, at 0 1, at 1 1, at 2 1, at 2 0 ] `shouldEqual` Left TooLong
  where
  at column row = { column, row }
  check path = map (map _.letter) (validate { min: 2, max: 4 } (boardOf [ "さ.ら", "いねこ", "ぬやま" ]) path)
