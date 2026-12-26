-- | 縦か横の一直線に並んだ単語。横は左から右、縦は上から下に読む。
module Core.Line
  ( Line
  , longest
  , through
  , everywhere
  ) where

import Prelude

import Core.Board (Board, Pos, tileAt)
import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Data.String (joinWith)
import Data.Traversable (traverse)

type Line = { word :: String, path :: Array Pos }

type Range = { min :: Int, max :: Int }

-- | 盤面全体の並び。横を先に下の段から、次に縦を左の列から並べる。
everywhere :: Range -> Board -> Array Line
everywhere range board =
  (Array.range 0 (board.size.rows - 1) >>= rowLines range board)
    <> (Array.range 0 (board.size.columns - 1) >>= columnLines range board)

-- | そのマスを含む並び。
through :: Range -> Board -> Pos -> Array Line
through range board pos =
  Array.filter (\line -> Array.elem pos line.path)
    (rowLines range board pos.row <> columnLines range board pos.column)

rowLines :: Range -> Board -> Int -> Array Line
rowLines range board row = windows range board do
  column <- Array.range 0 (board.size.columns - 1)
  pure { column, row }

columnLines :: Range -> Board -> Int -> Array Line
columnLines range board column = windows range board do
  row <- Array.range (board.size.rows - 1) 0
  pure { column, row }

-- | 一直線のマスから、駒が途切れずに続く部分をすべて取り出す。
windows :: Range -> Board -> Array Pos -> Array Line
windows range board cells = do
  start <- Array.range 0 (Array.length cells - 1)
  let longestHere = min range.max (Array.length cells - start)
  if longestHere < range.min then []
  else do
    length <- Array.range range.min longestHere
    let path = Array.slice start (start + length) cells
    case traverse (tileAt board) path of
      Nothing -> []
      Just tiles -> [ { word: joinWith "" (map _.letter tiles), path } ]

-- | 最も長いもの。同じ長さなら先に並んでいるもの。
longest :: Array Line -> Maybe Line
longest = foldl better Nothing
  where
  better best line = case best of
    Just current | Array.length current.path >= Array.length line.path -> best
    _ -> Just line
