-- | プレイの状態と、どの操作でも同じ、単語の判定と得点。
module Core.State
  ( Event(..)
  , Rejection(..)
  , Setup
  , State
  , WordMade
  , award
  , fresh
  , isNew
  , judge
  , lengths
  , points
  ) where

import Prelude

import Core.Board (Board, Supply, Tile)
import Core.Config (Amount, Rules, Score, Settings, Tiles, minWordLength)
import Core.Dictionary (Dictionary, contains)
import Core.Path (PathProblem)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe)
import Data.Set (Set)
import Data.String.CodePoints as String

-- | プレイの間は変わらないもの。easy は、ヒントで先に選ぶやさしい語。
type Setup =
  { rules :: Rules
  , settings :: Settings
  , tiles :: Tiles
  , dictionary :: Dictionary
  , easy :: Set String
  }

type WordMade = { word :: String, points :: Int }

-- | hand は、置く操作だけが使う手持ちの駒。timeLeftMs は、制限時間がなければ Nothing。
type State =
  { board :: Board
  , supply :: Supply
  , hand :: Array Tile
  , timeLeftMs :: Maybe Int
  , hintsLeft :: Amount
  , score :: Int
  , made :: Array WordMade
  }

data Rejection
  = InvalidPath PathProblem
  | NotInDictionary String
  | AlreadyUsed String
  | NotNeighbours
  | NoWord
  | CannotPlace

derive instance Eq Rejection

instance Show Rejection where
  show = case _ of
    InvalidPath problem -> "(InvalidPath " <> show problem <> ")"
    NotInDictionary word -> "(NotInDictionary " <> show word <> ")"
    AlreadyUsed word -> "(AlreadyUsed " <> show word <> ")"
    NotNeighbours -> "NotNeighbours"
    NoWord -> "NoWord"
    CannotPlace -> "CannotPlace"

-- | 1手で起きたこと。画面はこの順に見せる。
data Event
  -- | 入れ替えた、または置いた直後の状態
  = Moved State
  -- | 単語ができた。ids は消える駒の番号
  -- | 単語はできたが、駒は盤面に残る
  | Kept { made :: WordMade, ids :: Array Int }
  | Cleared { made :: WordMade, ids :: Array Int }
  -- | 消えた後、落下や補充まで済んだ状態
  | Settled State

fresh :: Setup -> Board -> Supply -> State
fresh { settings } board supply =
  { board
  , supply
  , hand: []
  , timeLeftMs: (_ * 1000) <$> settings.timeLimitSeconds
  , hintsLeft: settings.hints
  , score: 0
  , made: []
  }

lengths :: Setup -> { min :: Int, max :: Int }
lengths { rules, settings } = { min: minWordLength rules settings, max: rules.maxWordLength }

points :: Score -> Int -> Int
points score length = Int.pow length score.exponent * score.coefficient

-- | 辞書にあり、まだ使っていない単語か。
judge :: Setup -> State -> String -> Either Rejection WordMade
judge setup state word
  | not (contains setup.dictionary word) = Left (NotInDictionary word)
  | not setup.rules.allowRepeatedWords && Array.any (\made -> made.word == word) state.made = Left (AlreadyUsed word)
  | otherwise = Right { word, points: points setup.rules.score (String.length word) }

isNew :: Setup -> State -> String -> Boolean
isNew setup state word = case judge setup state word of
  Left _ -> false
  Right _ -> true

award :: WordMade -> State -> State
award made state = state { score = state.score + made.points, made = Array.snoc state.made made }
