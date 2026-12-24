-- | なぞった経路の検査。
module Core.Path
  ( Path
  , PathProblem(..)
  , adjacent
  , validate
  ) where

import Prelude

import Core.Board (Board, Pos, Tile, tileAt)
import Data.Array as Array
import Data.Either (Either(..), note)
import Data.Foldable (and)
import Data.Ord (abs)
import Data.Traversable (traverse)

type Path = Array Pos

data PathProblem
  = NoTile
  | SameTileTwice
  | NotAdjacent
  | TooShort
  | TooLong

derive instance Eq PathProblem

instance Show PathProblem where
  show = case _ of
    NoTile -> "NoTile"
    SameTileTwice -> "SameTileTwice"
    NotAdjacent -> "NotAdjacent"
    TooShort -> "TooShort"
    TooLong -> "TooLong"

-- | 縦、横、斜めの8方向で隣り合うか。
adjacent :: Pos -> Pos -> Boolean
adjacent a b = a /= b && abs (a.column - b.column) <= 1 && abs (a.row - b.row) <= 1

-- | 有効なら、通った駒を順に返す。
validate :: { min :: Int, max :: Int } -> Board -> Path -> Either PathProblem (Array Tile)
validate length board path = do
  tiles <- note NoTile (traverse (tileAt board) path)
  when (Array.length (Array.nub path) /= Array.length path) (Left SameTileTwice)
  unless (and (Array.zipWith adjacent path (Array.drop 1 path))) (Left NotAdjacent)
  when (Array.length path < length.min) (Left TooShort)
  when (Array.length path > length.max) (Left TooLong)
  pure tiles
