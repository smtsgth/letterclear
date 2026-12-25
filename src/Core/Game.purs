-- | 操作の種類に応じて、始め方、1手、終わり方を選ぶ。画面や時計のことは知らない。
module Core.Game
  ( Game
  , Hint
  , Move(..)
  , final
  , hint
  , movesLeft
  , play
  , start
  , tick
  , timeUp
  ) where

import Prelude

import Core.Board (Pos)
import Core.Config (Amount(..), Control)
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
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.Tuple (Tuple(..))

type Game = { setup :: Setup, state :: State }

data Move
  = Trace Path
  | Swap Pos Pos
  -- | 手持ちの駒の番号と、置くマス
  | Place Int Pos
  -- | 好きな文字と、置くマス
  | Write String Pos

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
  Write letter pos -> Place.write setup state letter pos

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
  Config.Place -> Place.movesLeft setup state

-- | 光らせるマス、手持ちの駒の番号、好きな文字を置くときの文字。
type Hint = { cells :: Array Pos, tile :: Maybe Int, letter :: Maybe String }

-- | ヒントを1つ出し、残りの回数を減らす。出せるものがなければ減らさない。
hint :: Game -> Maybe { hint :: Hint, game :: Game }
hint game@{ setup, state } = case state.hintsLeft of
  Limited 0 -> Nothing
  Limited count -> spend (Limited (count - 1)) <$> found
  Unlimited -> spend Unlimited <$> found
  where
  spend left shown = { hint: shown, game: game { state { hintsLeft = left } } }
  found = case setup.settings.control of
    Config.Trace -> Trace.hint setup state <#> \cells -> { cells, tile: Nothing, letter: Nothing }
    Config.Swap -> Swap.hint setup state <#> \(Tuple a b) -> { cells: [ a, b ], tile: Nothing, letter: Nothing }
    Config.Place
      | Config.freeLetters setup.settings ->
          Place.hintLetter setup state <#> \(Tuple letter pos) -> { cells: [ pos ], tile: Nothing, letter: Just letter }
      | otherwise -> Place.hint setup state <#> \(Tuple id pos) -> { cells: [ pos ], tile: Just id, letter: Nothing }

-- | 制限時間を、経過した分だけ減らす。
tick :: Int -> Game -> Game
tick elapsedMs game = game { state { timeLeftMs = map (\left -> max 0 (left - elapsedMs)) game.state.timeLeftMs } }

timeUp :: Game -> Boolean
timeUp game = game.state.timeLeftMs == Just 0
