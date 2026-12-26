module Test.Core.BoardSpec (spec) where

import Prelude

import Core.Board (Board, empty, placed, refill, remove, settle)
import Core.Config (Amount(..))
import Core.Random (below, fromSeed)
import Data.Array as Array
import Data.Foldable (and)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..), fst)
import Effect.Class (liftEffect)
import Test.Fixture (boardOf, drawn)
import Test.QuickCheck (quickCheck, (<?>))
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

spec :: Spec Unit
spec = describe "Core.Board" do
  it "抜けた駒の上が真下に落ちる" do
    let board = remove [ 4, 5 ] (boardOf [ "さくら", "いねこ", "ぬやま" ])
    drawn board `shouldEqual` [ "さくら", "い..", "ぬやま" ]
    drawn (settle board) `shouldEqual` [ "さ..", "いくら", "ぬやま" ]

  it "足りない補充は、下の段から、同じ段では左の列から埋める" do
    let
      board = boardOf [ "...", "あ..", "ああ." ]
      supply = { remaining: Limited 2, nextId: 100, gen: fromSeed 1 }
      result = refill [ { letter: "い", weight: 1 } ] board supply
    drawn result.board `shouldEqual` [ "...", "あい.", "ああい" ]
    result.supply.remaining `shouldEqual` Limited 0

  it "駒は欠けを通り抜けて落ち、欠けには何も入らない" do
    let
      board = boardOf [ "×あ×", "い×う", "え..", "×..", "お.×" ]
      supply = { remaining: Unlimited, nextId: 100, gen: fromSeed 1 }
      result = refill [ { letter: "ん", weight: 1 } ] (settle board) supply
    drawn (settle board) `shouldEqual` [ "×.×", "い×.", "え..", "×.う", "おあ×" ]
    drawn result.board `shouldEqual` [ "×ん×", "い×ん", "えんん", "×んう", "おあ×" ]

  it "weight が 0 の文字は出ない" do
    let result = refill weights (empty { size: { columns: 5, rows: 6 }, missing: [] }) { remaining: Unlimited, nextId: 0, gen: fromSeed 7 }
    Array.any (\p -> p.tile.letter == "う") (placed result.board) `shouldEqual` false

  it "残った駒の順序は変わらず、補充は上限と空きの少ないほうに合う" $ liftEffect $ quickCheck \seed limit0 holes ->
    let
      limit = limit0 `mod` 40
      full = (refill weights (empty { size: { columns: 5, rows: 6 }, missing: [] }) { remaining: Unlimited, nextId: 0, gen: fromSeed seed }).board
      gone = Array.nub (map (_ `mod` 30) (holes :: Array Int))
      left = settle (remove gone full)
      result = refill weights left { remaining: Limited limit, nextId: 30, gen: fromSeed seed }
      expected = min limit (Array.length gone)
      kept = and (Array.zipWith (\before after -> Array.take (Array.length before) after == before) (ids left) (ids result.board))
    in
      (kept && count result.board == count left + expected && result.supply.remaining == Limited (limit - expected))
        <?> show { seed, limit, gone }

  it "乱数は範囲を守り、同じ種から同じ値になる" $ liftEffect $ quickCheck \seed limit0 ->
    let
      limit = 1 + limit0 `mod` 1000
      Tuple value _ = below limit (fromSeed seed)
    in
      (value >= 0 && value < limit && value == fst (below limit (fromSeed seed))) <?> show { seed, limit, value }

  it "乱数が片寄らない" do
    let
      draw gen n = if n == 0 then [] else case below 4 gen of Tuple value next -> Array.cons value (draw next (n - 1))
      values = draw (fromSeed 3) 2000
      counts = map (\k -> Array.length (Array.filter (_ == k) values)) [ 0, 1, 2, 3 ]
    Array.find (\n -> n < 400 || n > 600) counts `shouldEqual` Nothing
  where
  weights = [ { letter: "あ", weight: 2 }, { letter: "い", weight: 1 }, { letter: "う", weight: 0 } ]

ids :: Board -> Array (Array Int)
ids board = map (map _.id <<< Array.catMaybes) board.columns

count :: Board -> Int
count = Array.length <<< placed
