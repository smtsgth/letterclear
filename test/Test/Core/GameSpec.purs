module Test.Core.GameSpec (spec) where

import Prelude

import Core.Board (placed)
import Core.Config (Amount(..))
import Core.Game (Event(..), Game, Rejection(..), Setup, play, points, start)
import Core.Path (PathProblem(..))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Test.Fixture (boardOf, failLeft, setupWith, shipped)
import Test.QuickCheck (quickCheck, (<?>))
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

spec :: Spec Unit
spec = describe "Core.Game" do
  it "得点は、文字数の2乗×10" do
    config <- shipped
    map (points config.rules.score) [ 2, 3, 4, 5 ] `shouldEqual` [ 40, 90, 160, 250 ]

  it "最初の盤面は埋まっていて、補充は減っていない" do
    game <- flip start 1 <$> setup
    Array.length (placed game.state.board) `shouldEqual` 30
    game.state.supply.remaining `shouldEqual` Limited 30

  it "単語を消すと、落ちて補充され、得点が入る" do
    game <- example
    result <- failLeft (play neko game)
    result.events `shouldEqual` [ Made { word: "ねこ", points: 40 }, Removed [ 4, 5 ], Added [ 100, 101 ] ]
    result.game.state.score `shouldEqual` 40
    Array.length (placed result.game.state.board) `shouldEqual` 9
    result.game.state.supply.remaining `shouldEqual` Limited 28
    -- 仕様書の例のとおり、落ちた「く」と「さ」がつながる
    next <- failLeft (play [ at 0 2, at 1 1, at 2 1 ] result.game)
    next.game.state.score `shouldEqual` 130

  it "辞書にない語、逆読み、無効な経路を拒む" do
    game <- example
    rejection [ at 0 0, at 1 0 ] game `shouldEqual` Left (NotInDictionary "ぬや")
    rejection (Array.reverse neko) game `shouldEqual` Left (NotInDictionary "こね")
    rejection [ at 1 1 ] game `shouldEqual` Left (InvalidPath TooShort)

  it "同じ単語は1度だけ。設定で繰り返しを許せる" do
    game <- example
    let used = game { state { made = [ { word: "ねこ", points: 40 } ] } }
    rejection neko used `shouldEqual` Left (AlreadyUsed "ねこ")
    rejection neko (used { setup { rules { allowRepeatedWords = true } } }) `shouldEqual` Right unit

  it "同じ設定、種、手順から同じ結果になる" do
    prepared <- setup
    liftEffect $ quickCheck \seed moves ->
      let
        run = foldl step (start prepared seed) (moves :: Array Int)
        again = foldl step (start prepared seed) moves
      in
        (run.state.board == again.state.board && run.state.score == again.state.score) <?> show { seed, moves }
  where
  at column row = { column, row }
  neko = [ at 1 1, at 2 1 ]
  rejection path = void <<< play path

  step :: Game -> Int -> Game
  step game n = case play [ at (n `mod` 5) 0, at ((n + 1) `mod` 5) 0 ] game of
    Left _ -> game
    Right result -> result.game

  setup :: Aff Setup
  setup = do
    config <- shipped
    setupWith config.tiles config [ "さくら", "ねこ" ]

  example :: Aff Game
  example = do
    game <- flip start 1 <$> setup
    pure game
      { state
          { board = boardOf [ "さくら", "いねこ", "ぬやま" ]
          , supply { nextId = 100 }
          }
      }
