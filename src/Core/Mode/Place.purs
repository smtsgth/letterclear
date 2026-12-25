-- | 置く操作。手持ちの駒を空きマスに置き、一直線に並んだ単語を消す。
module Core.Mode.Place
  ( hint
  , play
  , start
  ) where

import Prelude

import Core.Board (Board, Pos, Supply, draw, drawMany, empty, gaps, put, remove, tileAt)
import Core.Config (Amount(..))
import Core.Line (everywhere, longest, through)
import Core.Random (Gen, below)
import Core.State (Event(..), Rejection(..), Setup, State, award, fresh, isNew, judge, lengths)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..), note)
import Data.Foldable (foldl)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Set as Set
import Data.Tuple (Tuple(..))

-- | 一部のマスにだけ、単語が並ばないように駒を置く。最初の手持ちも補充の数に含めない。
-- | 文字の設定によっては並びを避けられないので、回数に限りを付ける。
start :: Setup -> Supply -> State
start setup supply = state { hand = hand, supply = rest { remaining = supply.remaining } }
  where
  size = setup.settings.board
  place = setup.rules.modes.place
  filled = Int.floor (Int.toNumber (size.columns * size.rows) * place.filledRatio)

  attempt :: Int -> Supply -> State
  attempt tries source =
    let
      Tuple cells gen = choose filled (gaps (empty size)) source.gen
      Tuple tiles left = drawMany filled setup.tiles.tiles (source { gen = gen })
      board = foldl (\b (Tuple pos tile) -> put pos (Just tile) b) (empty size) (Array.zip cells tiles)
    in
      if tries <= 1 || not (Array.any (isWord board) (everywhere (lengths setup) board)) then fresh setup board left
      else attempt (tries - 1) left

  isWord :: forall r. Board -> { word :: String | r } -> Boolean
  isWord board line = isNew setup (fresh setup board supply) line.word

  state = attempt 2000 (supply { remaining = Unlimited })
  Tuple hand rest = drawMany place.handSize setup.tiles.tiles state.supply

-- | 重ならないように、いくつか選ぶ。
choose :: forall a. Int -> Array a -> Gen -> Tuple (Array a) Gen
choose count items gen
  | count <= 0 || Array.null items = Tuple [] gen
  | otherwise =
      let
        Tuple index next = below (Array.length items) gen
        Tuple others last = choose (count - 1) (fromMaybe [] (Array.deleteAt index items)) next
      in
        Tuple (maybe others (Array.cons <@> others) (items !! index)) last

-- | id は手持ちの駒の番号。
play :: Setup -> State -> Int -> Pos -> Either Rejection (Array Event)
play setup state id pos = do
  tile <- note CannotPlace (Array.find (\t -> t.id == id) state.hand)
  when (isJust (tileAt state.board pos) || not (inside pos)) (Left CannotPlace)
  let
    others = Array.filter (\t -> t.id /= id) state.hand
    board = put pos (Just tile) state.board
    moved = case draw setup.tiles.tiles state.supply of
      Nothing -> state { board = board, hand = others }
      Just (Tuple next supply) -> state { board = board, hand = Array.snoc others next, supply = supply }
  pure case longest (Array.filter (isNew setup state <<< _.word) (through (lengths setup) board pos)) of
    Nothing -> [ Moved moved ]
    Just line -> case judge setup state line.word of
      Left _ -> [ Moved moved ]
      Right made ->
        let
          ids = map _.id (Array.mapMaybe (tileAt board) line.path)
        in
          [ Moved moved, Cleared { made, ids }, Settled (award made moved { board = remove ids board }) ]
  where
  size = state.board.size
  inside p = p.column >= 0 && p.column < size.columns && p.row >= 0 && p.row < size.rows

-- | 単語ができる、手持ちの駒の番号と置き場所。やさしい語ができるものを先に選ぶ。
hint :: Setup -> State -> Maybe (Tuple Int Pos)
hint setup state = Array.head (making easy <> making (isNew setup state))
  where
  easy word = Set.member word setup.easy && isNew setup state word
  making accept = do
    tile <- state.hand
    pos <- gaps state.board
    let board = put pos (Just tile) state.board
    if Array.any (accept <<< _.word) (through (lengths setup) board pos) then [ Tuple tile.id pos ] else []
