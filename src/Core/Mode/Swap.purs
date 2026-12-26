-- | 自動判定の操作。上下左右の隣の駒と入れ替え、一直線に並んだ単語を自動で消す。
module Core.Mode.Swap
  ( hint
  , neighbours
  , play
  , start
  , swapped
  , swaps
  ) where

import Prelude

import Core.Board (Board, Pos, Supply, empty, placed, put, refill, remove, settle, tileAt)
import Core.Config (Amount(..), boardShape)
import Core.Line (Line, everywhere, longest, through)
import Core.State (Event(..), Rejection(..), Setup, State, WordMade, award, fresh, isNew, judge, lengths)
import Data.Array as Array
import Data.Either (Either(..), hush)
import Data.Maybe (Maybe(..), isJust)
import Data.Ord (abs)
import Data.Set as Set
import Data.Tuple (Tuple(..))

-- | 単語が1つも並んでおらず、作れる入れ替えが1か所以上ある盤面になるまで作り直す。
-- | 文字の設定によっては見つからないので、回数に限りを付ける。
start :: Setup -> Supply -> State
start setup supply = attempt 2000 (supply { remaining = Unlimited })
  where
  attempt :: Int -> Supply -> State
  attempt tries source =
    let
      filled = refill setup.tiles.tiles (empty (boardShape setup.rules setup.settings)) source
      state = fresh setup filled.board (filled.supply { remaining = supply.remaining })
    in
      if tries <= 1 || (not (isJust (found setup state)) && not (Array.null (swaps setup state))) then state
      else attempt (tries - 1) filled.supply

neighbours :: Pos -> Pos -> Boolean
neighbours a b = abs (a.column - b.column) + abs (a.row - b.row) == 1

swapped :: Pos -> Pos -> Board -> Board
swapped a b board = put a (tileAt board b) (put b (tileAt board a) board)

play :: Setup -> State -> Pos -> Pos -> Either Rejection (Array Event)
play setup state a b
  | not (neighbours a b && isJust (tileAt state.board a) && isJust (tileAt state.board b)) = Left NotNeighbours
  | otherwise =
      let
        moved = state { board = swapped a b state.board }
      in
        case chain setup [] moved of
          [] -> Left NoWord
          events -> Right (Array.cons (Moved moved) events)

-- | 並んだ単語がなくなるまで、1つずつ消す。
-- | 同じ単語を何度も使える設定でも必ず止まるよう、1回の連鎖では同じ単語を1度しか消さない。
chain :: Setup -> Array String -> State -> Array Event
chain setup cleared state = case foundExcept cleared setup state of
  Nothing -> []
  Just (Tuple line made) ->
    let
      ids = map _.id (Array.mapMaybe (tileAt state.board) line.path)
      filled = refill setup.tiles.tiles (settle (remove ids state.board)) state.supply
      next = award made state { board = filled.board, supply = filled.supply }
    in
      [ Cleared { made: [ made ], ids }, Settled next ] <> chain setup (Array.snoc cleared made.word) next

found :: Setup -> State -> Maybe (Tuple Line WordMade)
found = foundExcept []

foundExcept :: Array String -> Setup -> State -> Maybe (Tuple Line WordMade)
foundExcept cleared setup state = do
  line <- longest (Array.filter ok (everywhere (lengths setup) state.board))
  made <- hush (judge setup state line.word)
  pure (Tuple line made)
  where
  ok line = not (Array.elem line.word cleared) && isNew setup state line.word

-- | 入れ替えると単語ができる、2つのマスの組。
swaps :: Setup -> State -> Array (Tuple Pos Pos)
swaps setup state = swapsMaking (isNew setup state) setup state

-- | 単語ができる入れ替えを1つ。やさしい語ができるものを先に選ぶ。
hint :: Setup -> State -> Maybe (Tuple Pos Pos)
hint setup state = Array.head (swapsMaking easy setup state <> swaps setup state)
  where
  easy word = Set.member word setup.easy && isNew setup state word

swapsMaking :: (String -> Boolean) -> Setup -> State -> Array (Tuple Pos Pos)
swapsMaking accept setup state = do
  { pos } <- placed state.board
  other <- [ pos { column = pos.column + 1 }, pos { row = pos.row + 1 } ]
  if isJust (tileAt state.board other) && makes pos other then [ Tuple pos other ] else []
  where
  makes a b =
    let
      board = swapped a b state.board
      ok pos = Array.any (accept <<< _.word) (through (lengths setup) board pos)
    in
      ok a || ok b
