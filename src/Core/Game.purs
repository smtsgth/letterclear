-- | 1手の適用と得点。画面や時計のことは知らない。
module Core.Game
  ( Event(..)
  , Game
  , Rejection(..)
  , Setup
  , State
  , WordMade
  , play
  , points
  , start
  ) where

import Prelude

import Core.Board (Board, Supply, empty, refill, remove)
import Core.Config (Amount(..), Rules, Score, Settings, Tiles)
import Core.Dictionary (Dictionary, contains)
import Core.Path (Path, PathProblem, validate)
import Core.Random (fromSeed)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.String (joinWith)

-- | プレイの間は変わらないもの。
type Setup =
  { rules :: Rules
  , settings :: Settings
  , tiles :: Tiles
  , dictionary :: Dictionary
  }

type WordMade = { word :: String, points :: Int }

type State =
  { board :: Board
  , supply :: Supply
  , score :: Int
  , made :: Array WordMade
  }

type Game = { setup :: Setup, state :: State }

data Rejection
  = InvalidPath PathProblem
  | NotInDictionary String
  | AlreadyUsed String

derive instance Eq Rejection

instance Show Rejection where
  show = case _ of
    InvalidPath problem -> "(InvalidPath " <> show problem <> ")"
    NotInDictionary word -> "(NotInDictionary " <> show word <> ")"
    AlreadyUsed word -> "(AlreadyUsed " <> show word <> ")"

-- | 1手で起きたこと。画面はこの順に見せる。数は駒の番号。
data Event
  = Made WordMade
  | Removed (Array Int)
  | Added (Array Int)

derive instance Eq Event

instance Show Event where
  show = case _ of
    Made made -> "(Made " <> show made <> ")"
    Removed ids -> "(Removed " <> show ids <> ")"
    Added ids -> "(Added " <> show ids <> ")"

-- | 最初に並べる駒は、補充の数に含めない。
start :: Setup -> Int -> Game
start setup seed =
  { setup
  , state:
      { board: filled.board
      , supply: filled.supply { remaining = setup.settings.refill }
      , score: 0
      , made: []
      }
  }
  where
  filled = refill setup.tiles.tiles (empty setup.settings.board)
    { remaining: Unlimited, nextId: 0, gen: fromSeed seed }

points :: Score -> Int -> Int
points score length = Int.pow length score.exponent * score.coefficient

play :: Path -> Game -> Either Rejection { game :: Game, events :: Array Event }
play path { setup, state } =
  case validate { min: setup.settings.minWordLength, max: setup.rules.maxWordLength } state.board path of
    Left problem -> Left (InvalidPath problem)
    Right tiles
      | not (contains setup.dictionary word) -> Left (NotInDictionary word)
      | used && not setup.rules.allowRepeatedWords -> Left (AlreadyUsed word)
      | otherwise ->
          Right
            { game:
                { setup
                , state:
                    { board: filled.board
                    , supply: filled.supply
                    , score: state.score + made.points
                    , made: Array.snoc state.made made
                    }
                }
            , events: [ Made made, Removed ids, Added filled.added ]
            }
          where
          word = joinWith "" (map _.letter tiles)
          used = Array.any (\m -> m.word == word) state.made
          made = { word, points: points setup.rules.score (Array.length tiles) }
          ids = map _.id tiles
          filled = refill setup.tiles.tiles (remove ids state.board) state.supply
