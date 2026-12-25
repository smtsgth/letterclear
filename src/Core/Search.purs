-- | 隣り合う駒をつないで作れる単語の探索。
module Core.Search
  ( makeable
  , paths
  ) where

import Prelude

import Core.Board (Board, Pos, placed, tileAt)
import Core.Dictionary (Dictionary, hasPrefix)
import Core.Path (Path)
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set

-- | accept が認める単語を、重複なしで集める。
makeable :: { min :: Int, max :: Int } -> Dictionary -> (String -> Boolean) -> Board -> Set String
makeable range dictionary accept board = Set.fromFoldable (map _.word (search range dictionary accept board))

-- | accept が認める単語になる、すべてのつなぎ方。
paths :: { min :: Int, max :: Int } -> Dictionary -> (String -> Boolean) -> Board -> Array Path
paths range dictionary accept board = map _.path (search range dictionary accept board)

-- | 各駒から隣へ伸ばし、その文字で始まる語がなくなったら打ち切る。
search
  :: { min :: Int, max :: Int }
  -> Dictionary
  -> (String -> Boolean)
  -> Board
  -> Array { word :: String, path :: Path }
search range dictionary accept board = placed board >>= \{ pos } -> extend [] "" pos
  where
  extend :: Path -> String -> Pos -> Array { word :: String, path :: Path }
  extend before prefix pos = case tileAt board pos of
    Nothing -> []
    Just tile ->
      let
        path = Array.snoc before pos
        word = prefix <> tile.letter
        length = Array.length path
        here = if length >= range.min && accept word then [ { word, path } ] else []
      in
        if Array.elem pos before || not (hasPrefix dictionary word) then []
        else if length >= range.max then here
        else here <> (around pos >>= extend path word)

around :: Pos -> Array Pos
around pos = do
  column <- [ pos.column - 1, pos.column, pos.column + 1 ]
  row <- [ pos.row - 1, pos.row, pos.row + 1 ]
  if column == pos.column && row == pos.row then [] else [ { column, row } ]
