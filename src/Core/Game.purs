-- | 操作の種類に応じて、始め方、1手、終わり方を選ぶ。画面や時計のことは知らない。
module Core.Game
  ( Game
  , Move(..)
  , final
  , movesLeft
  , play
  , start
  ) where

import Prelude

import Core.Board (Pos, gaps)
import Core.Config (Control)
import Core.Config as Config
import Core.Mode.Place as Place
import Core.Mode.Swap as Swap
import Core.Mode.Trace as Trace
import Core.Path (Path)
import Core.Random (fromSeed)
import Core.State (Event(..), Rejection, Setup, State)
import Data.Array as Array
import Data.Either (Either)
import Data.Foldable (foldl)
import Data.Set as Set

type Game = { setup :: Setup, state :: State }

data Move
  = Trace Path
  | Swap Pos Pos
  -- | 手持ちの駒の番号と、置くマス
  | Place Int Pos

derive instance Eq Move

start :: Setup -> Int -> Game
start setup seed = { setup, state: begin setup.settings.control setup supply }
  where
  supply = { remaining: setup.settings.refill, nextId: 0, gen: fromSeed seed }

  begin :: Control -> _
  begin = case _ of
    Config.Trace -> Trace.start
    Config.Swap -> Swap.start
    Config.Place -> Place.start

play :: Move -> Game -> Either Rejection (Array Event)
play move { setup, state } = case move of
  Trace path -> Trace.play setup state path
  Swap a b -> Swap.play setup state a b
  Place id pos -> Place.play setup state id pos

-- | 出来事がすべて済んだ後の状態。
final :: Array Event -> Game -> Game
final events game = game { state = foldl next game.state events }
  where
  next state = case _ of
    Moved after -> after
    Cleared _ -> state
    Settled after -> after

-- | 残っている手の数。0 なら終わり。
-- | なぞる操作では作れる単語、自動判定では単語ができる入れ替え、置く操作では置ける手持ちを数える。
movesLeft :: Game -> Int
movesLeft { setup, state } = case setup.settings.control of
  Config.Trace -> Set.size (Trace.words setup state)
  Config.Swap -> Array.length (Swap.swaps setup state)
  Config.Place -> min (Array.length state.hand) (Array.length (gaps state.board))
