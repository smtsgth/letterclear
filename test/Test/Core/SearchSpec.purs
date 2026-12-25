module Test.Core.SearchSpec (spec) where

import Prelude

import Core.Board (empty, refill)
import Core.Config (Amount(..))
import Core.Dictionary (contains, parse)
import Core.Path (Path, validate)
import Core.Random (fromSeed)
import Core.Search (makeable, paths)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Set as Set
import Data.String (joinWith)
import Effect.Class (liftEffect)
import Foreign.Object as Object
import Test.Fixture (failLeft)
import Test.QuickCheck (quickCheck', (<?>))
import Test.Spec (Spec, describe, it)

spec :: Spec Unit
spec = describe "Core.Search" do
  it "小さな盤面で、打ち切りなしの総当たりと一致する" do
    dictionary <- failLeft (parse tiles "ああい\nあい\nあいう\nいう\nいうあ\nうあいう\nうう")
    liftEffect $ quickCheck' 50 \seed -> do
      let
        board = (refill tiles.tiles (empty { size: { columns: 3, rows: 2 }, missing: [] }) { remaining: Limited 5, nextId: 0, gen: fromSeed seed }).board
        accept = contains dictionary
        spell path = case validate range board path of
          Left _ -> []
          Right found -> [ joinWith "" (map _.letter found) ]
        expected = Set.fromFoldable (Array.filter accept (everyPath >>= spell))
        viaPaths = Set.fromFoldable (paths range dictionary accept board >>= spell)
      (makeable range dictionary accept board == expected && viaPaths == expected) <?> show { seed, expected }
  where
  range = { min: 2, max: 4 }
  tiles =
    { script: ""
    , tiles: [ { letter: "あ", weight: 1 }, { letter: "い", weight: 1 }, { letter: "う", weight: 1 } ]
    , enlarge: Object.empty
    , keyboard: []
    }

-- | 3×2 の盤面で、同じマスを使わない2〜4マスのすべての順。
everyPath :: Array Path
everyPath = grow [ [] ] >>= \one -> grow [ one ] >>= \two -> [ two ] <> (grow [ two ] >>= \three -> [ three ] <> grow [ three ])
  where
  grow before = do
    path <- before
    column <- [ 0, 1, 2 ]
    row <- [ 0, 1 ]
    if Array.elem { column, row } path then [] else [ Array.snoc path { column, row } ]
