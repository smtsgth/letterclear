-- | 画面の座標とマスの対応。
module UI.Geometry
  ( Box
  , Point
  , cellAt
  , cellsBetween
  ) where

import Prelude

import Core.Board (Pos)
import Core.Config (BoardSize)
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Number (sqrt)

type Point = { x :: Number, y :: Number }

type Box = { left :: Number, bottom :: Number, width :: Number }

-- | 斜めになぞりやすいよう、マスの中心から radius(マスの幅に対する比)以内だけを拾う。
cellAt :: Number -> BoardSize -> Box -> Point -> Maybe Pos
cellAt radius size box point
  | inside && near = Just { column, row }
  | otherwise = Nothing
      where
      cell = box.width / Int.toNumber size.columns
      x = (point.x - box.left) / cell
      y = (box.bottom - point.y) / cell
      column = Int.floor x
      row = Int.floor y
      dx = x - Int.toNumber column - 0.5
      dy = y - Int.toNumber row - 0.5
      inside = column >= 0 && column < size.columns && row >= 0 && row < size.rows
      near = sqrt (dx * dx + dy * dy) <= radius

-- | 速く動かしても途中のマスを飛ばさないよう、2点の間を細かくたどる。
cellsBetween :: Number -> BoardSize -> Box -> Point -> Point -> Array Pos
cellsBetween radius size box from to = Array.mapMaybe (cellAt radius size box <<< at) (Array.range 1 steps)
  where
  cell = box.width / Int.toNumber size.columns
  dx = to.x - from.x
  dy = to.y - from.y
  steps = max 1 (Int.ceil (sqrt (dx * dx + dy * dy) / cell * 5.0))
  at n = { x: from.x + dx * ratio, y: from.y + dy * ratio }
    where
    ratio = Int.toNumber n / Int.toNumber steps
