module Test.Core.LineSpec (spec) where

import Prelude

import Core.Line (everywhere, longest, through)
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Test.Fixture (boardOf)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

spec :: Spec Unit
spec = describe "Core.Line" do
  it "横は左から右、縦は上から下に読み、空きをまたがない" do
    words (everywhere range (boardOf [ "あいう", "え.か", "きくけ" ])) `shouldEqual` [ "きくけ", "あいう", "あえき", "うかけ" ]
  it "そのマスを含む並びだけを選ぶ" do
    words (through range (boardOf [ "あいう", "えおか", "きくけ" ]) { column: 1, row: 2 }) `shouldEqual` [ "あいう", "いおく" ]
  it "最も長いものを選び、同じ長さなら先のものを選ぶ" do
    (_.word <$> longest (everywhere range (boardOf [ "あいう", "えおか" ]))) `shouldEqual` Just "えおか"
    (_.word <$> longest (everywhere range (boardOf [ "あい", "えお", "きく", "けこ" ]))) `shouldEqual` Just "あえきけ"
  where
  range = { min: 3, max: 8 }
  words = Array.nub <<< map _.word
