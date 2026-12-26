-- | 盤面と、駒の削除、落下、補充。どのマスも空きにできる。
-- | 「空き」は駒が入っていないマス、「欠け」は盤面の形にないマスのこと。
module Core.Board
  ( Board
  , module Config
  , Placed
  , Supply
  , Tile
  , cells
  , draw
  , drawMany
  , empty
  , exists
  , gaps
  , placed
  , put
  , refill
  , remove
  , settle
  , tileAt
  ) where

import Prelude

import Core.Config (Amount(..), BoardShape, BoardSize, Pos, TileWeight)
import Core.Config (Pos) as Config
import Core.Random (Gen, weighted)
import Data.Array ((!!))
import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))

type Tile = { id :: Int, letter :: String }

type Placed = { tile :: Tile, pos :: Pos }

-- | 列ごとに、マスを下から上へ並べる。欠けも Nothing で場所を取る。
type Board = { size :: BoardSize, missing :: Array Pos, columns :: Array (Array (Maybe Tile)) }

-- | これから出てくる駒の元。
type Supply = { remaining :: Amount, nextId :: Int, gen :: Gen }

empty :: BoardShape -> Board
empty { size, missing } = { size, missing, columns: Array.replicate size.columns (Array.replicate size.rows Nothing) }

-- | 盤面の中にあり、欠けていないマスか。
exists :: Board -> Pos -> Boolean
exists { size, missing } pos =
  pos.column >= 0 && pos.column < size.columns && pos.row >= 0 && pos.row < size.rows && not (Array.elem pos missing)

tileAt :: Board -> Pos -> Maybe Tile
tileAt board pos = join (board.columns !! pos.column >>= (_ !! pos.row))

put :: Pos -> Maybe Tile -> Board -> Board
put pos tile board = board
  { columns = fromMaybe board.columns
      (Array.modifyAt pos.column (\column -> fromMaybe column (Array.updateAt pos.row tile column)) board.columns)
  }

-- | 下の段から、同じ段では左の列から並べた、欠けていないすべてのマス。
cells :: Board -> Array Pos
cells board = Array.filter (exists board) do
  row <- Array.range 0 (board.size.rows - 1)
  column <- Array.range 0 (board.size.columns - 1)
  pure { column, row }

placed :: Board -> Array Placed
placed board = Array.mapMaybe (\pos -> { tile: _, pos } <$> tileAt board pos) (cells board)

-- | 空いているマス。並びは cells と同じ。
gaps :: Board -> Array Pos
gaps board = Array.filter (\pos -> tileAt board pos == Nothing) (cells board)

remove :: Array Int -> Board -> Board
remove ids board = board { columns = map (map (_ >>= keep)) board.columns }
  where
  keep tile = if Array.elem tile.id ids then Nothing else Just tile

-- | 上の駒を真下に落とす。途中の欠けは通り抜け、空きは上に集まる。
settle :: Board -> Board
settle board = board { columns = Array.mapWithIndex fall board.columns }
  where
  fall column tiles = (foldl land { rest: Array.catMaybes tiles, landed: [] } (Array.range 0 (board.size.rows - 1))).landed
    where
    land { rest, landed } row
      | exists board { column, row } = { rest: Array.drop 1 rest, landed: Array.snoc landed (Array.head rest) }
      | otherwise = { rest, landed: Array.snoc landed Nothing }

-- | 駒を1個引く。補充が尽きていれば Nothing。
draw :: Array TileWeight -> Supply -> Maybe (Tuple Tile Supply)
draw weights supply = case supply.remaining of
  Limited n
    | n <= 0 -> Nothing
    | otherwise -> Just (next (Limited (n - 1)))
  Unlimited -> Just (next Unlimited)
  where
  Tuple letter gen = weighted weights supply.gen
  next remaining = Tuple { id: supply.nextId, letter } { remaining, nextId: supply.nextId + 1, gen }

drawMany :: Int -> Array TileWeight -> Supply -> Tuple (Array Tile) Supply
drawMany count weights supply = foldl add (Tuple [] supply) (Array.replicate count unit)
  where
  add drawn@(Tuple tiles rest) _ = case draw weights rest of
    Nothing -> drawn
    Just (Tuple tile left) -> Tuple (Array.snoc tiles tile) left

-- | 空いたマスを、下の段から、同じ段では左の列から埋める。
refill :: Array TileWeight -> Board -> Supply -> { board :: Board, supply :: Supply }
refill weights board supply = { board: foldl fill board (Array.zip targets tiles), supply: left }
  where
  targets = gaps board
  Tuple tiles left = drawMany (Array.length targets) weights supply
  fill state (Tuple pos tile) = put pos (Just tile) state
