-- | 盤面と、駒の削除、落下、補充。
module Core.Board
  ( Board
  , Placed
  , Pos
  , Supply
  , Tile
  , empty
  , placed
  , refill
  , remove
  , tileAt
  ) where

import Prelude

import Core.Config (Amount(..), BoardSize, TileWeight)
import Core.Random (Gen, weighted)
import Data.Array ((!!))
import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))

type Tile = { id :: Int, letter :: String }

-- | 列は左から、段は下から、どちらも 0 から数える。
type Pos = { column :: Int, row :: Int }

type Placed = { tile :: Tile, pos :: Pos }

-- | 列ごとに、駒を下から上へ並べる。列から抜けば、上の駒は自然に落ちる。
type Board = { rows :: Int, columns :: Array (Array Tile) }

-- | これから出てくる駒の元。
type Supply = { remaining :: Amount, nextId :: Int, gen :: Gen }

empty :: BoardSize -> Board
empty size = { rows: size.rows, columns: Array.replicate size.columns [] }

tileAt :: Board -> Pos -> Maybe Tile
tileAt board pos = board.columns !! pos.column >>= (_ !! pos.row)

placed :: Board -> Array Placed
placed board = join (Array.mapWithIndex column board.columns)
  where
  column c = Array.mapWithIndex \r tile -> { tile, pos: { column: c, row: r } }

remove :: Array Int -> Board -> Board
remove ids board = board { columns = map (Array.filter keep) board.columns }
  where
  keep tile = not (Array.elem tile.id ids)

-- | 空いたマスを、下の段から、同じ段では左の列から埋める。
refill :: Array TileWeight -> Board -> Supply -> { board :: Board, supply :: Supply, added :: Array Int }
refill weights board supply = foldl add { board, supply, added: [] } targets
  where
  targets = case supply.remaining of
    Unlimited -> gaps
    Limited n -> Array.take n gaps

  gaps = do
    row <- Array.range 0 (board.rows - 1)
    Tuple column tiles <- Array.mapWithIndex Tuple board.columns
    if row >= Array.length tiles then [ column ] else []

  add state column =
    { board: state.board { columns = fromMaybe state.board.columns grown }
    , supply: { remaining: spend state.supply.remaining, nextId: id + 1, gen }
    , added: Array.snoc state.added id
    }
    where
    id = state.supply.nextId
    Tuple letter gen = weighted weights state.supply.gen
    grown = Array.modifyAt column (_ `Array.snoc` { id, letter }) state.board.columns

  spend = case _ of
    Limited n -> Limited (n - 1)
    Unlimited -> Unlimited
