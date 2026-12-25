module Test.Core.RecordsSpec (spec) where

import Prelude

import Core.Config (Amount(..), Control(..))
import Core.Records (Entry, best, entryOf, for, insert)
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Foreign.Object as Object
import Core.Game (start)
import Test.Fixture (setupWith, shipped)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

entry :: Int -> String -> Entry
entry score date = { score, date, words: 1, longest: "ねこ" }

spec :: Spec Unit
spec = describe "Core.Records" do
  it "得点の高い順に、決まった数だけ残す。同じ得点なら先の記録が上" do
    { rules } <- shipped
    let
      scores = [ entry 40 "a", entry 90 "b", entry 90 "c", entry 10 "d", entry 250 "e", entry 160 "f" ]
      records = foldl (flip (insert rules rules.defaults)) Object.empty scores
    map _.date (for rules rules.defaults records) `shouldEqual` [ "e", "f", "b", "c", "a" ]
    best rules rules.defaults records `shouldEqual` Just 250

  it "設定の組み合わせが違えば、別の記録になる" do
    { rules } <- shipped
    let records = insert rules rules.defaults (entry 40 "a") Object.empty
    best rules (rules.defaults { refill = Limited 70 }) records `shouldEqual` Nothing

  it "形を選べるようにする前の長方形の記録を読める。形が違えば分ける" do
    { rules } <- shipped
    let
      old = """{"timeLimitSeconds":null,"refill":30,"minWordLength":2,"hints":3,"control":"trace","board":{"rows":6,"columns":5}}"""
    for rules rules.defaults (Object.singleton old [ entry 40 "a" ]) `shouldEqual` [ entry 40 "a" ]
    best rules (rules.defaults { shape = Just "convex" }) (insert rules rules.defaults (entry 40 "a") Object.empty) `shouldEqual` Nothing

  it "最短の長さが固定の操作では、選んであった長さの違いで分けない" do
    { rules } <- shipped
    let
      swap = rules.defaults { control = Swap }
      records = insert rules (swap { minWordLength = 2 }) (entry 90 "a") Object.empty
    best rules (swap { minWordLength = 3 }) records `shouldEqual` Just 90

  it "作った単語の数と、最も長い単語を残す" do
    config <- shipped
    setup <- setupWith config.tiles config [ "ねこ" ]
    let
      made word = { word, points: 0 }
      state = (start setup 1).state { score = 170, made = map made [ "ねこ", "さくら", "いるか" ] }
    entryOf "2026/1/2" state `shouldEqual` { score: 170, date: "2026/1/2", words: 3, longest: "さくら" }
