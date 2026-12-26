-- | 設定ファイルの文言を画面に出す文にする。
module UI.Text
  ( Cell
  , boardText
  , controlText
  , clockText
  , entryText
  , figure
  , fill
  , hintsText
  , minWordLengthText
  , refillText
  , rejectionText
  , shapeText
  , summary
  , timeLimitText
  ) where

import Prelude

import Core.Config (Amount(..), BoardSize, Control(..), Rules, Settings, Text, minWordLength)
import Core.Path (PathProblem(..))
import Core.Records (Entry)
import Core.State (Rejection(..), Setup)
import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll, split)
import Data.String.CodeUnits (singleton, toCharArray)
import Data.Tuple (Tuple(..))

-- | 文言の {名前} を値に置き換える。
fill :: String -> Array (Tuple String String) -> String
fill = foldl \text (Tuple name value) -> replaceAll (Pattern ("{" <> name <> "}")) (Replacement value) text

controlText :: Text -> Control -> String
controlText text = case _ of
  Trace -> text.controlTrace
  Swap -> text.controlSwap
  Place -> text.controlPlace

refillText :: Text -> Amount -> String
refillText text = case _ of
  Limited 0 -> text.refillNone
  Limited count -> fill text.refillCount [ Tuple "count" (show count) ]
  Unlimited -> text.refillUnlimitedChoice

boardText :: Text -> BoardSize -> String
boardText text { columns, rows } =
  fill text.boardSize [ Tuple "columns" (show columns), Tuple "rows" (show rows) ]

shapeText :: Text -> Rules -> Maybe String -> String
shapeText text rules shape = maybe text.shapeRectangle _.name (shape >>= \id -> Array.find (\option -> option.id == id) rules.shapes)

minWordLengthText :: Text -> Int -> String
minWordLengthText text count = fill text.minWordLengthCount [ Tuple "count" (show count) ]

timeLimitText :: Text -> Maybe Int -> String
timeLimitText text = case _ of
  Nothing -> text.timeLimitNone
  Just seconds
    | seconds `mod` 60 == 0 -> fill text.timeLimitMinutes [ Tuple "minutes" (show (seconds / 60)) ]
    | otherwise -> fill text.timeLimitSeconds [ Tuple "seconds" (show seconds) ]

hintsText :: Text -> Amount -> String
hintsText text = case _ of
  Limited 0 -> text.hintsNone
  Limited count -> fill text.hintsCount [ Tuple "count" (show count) ]
  Unlimited -> text.hintsUnlimited

-- | 残り時間。0秒と出ている間に遊べないよう、端数は切り上げる。
clockText :: Text -> Int -> String
clockText text leftMs = fill text.timeLeft [ Tuple "minutes" (show (seconds / 60)), Tuple "seconds" (padded (seconds `mod` 60)) ]
  where
  seconds = (leftMs + 999) / 1000
  padded n = if n < 10 then "0" <> show n else show n

entryText :: Text -> Entry -> String
entryText text entry = fill text.recordLine
  [ Tuple "points" (show entry.score)
  , Tuple "words" (show entry.words)
  , Tuple "longest" entry.longest
  , Tuple "date" entry.date
  ]

type Cell = { letter :: Maybe String, marked :: Boolean }

-- | 遊び方の図。「/」で段を分け、「*」は直前の駒を光らせ、「・」は空きにする。
figure :: String -> Array (Array Cell)
figure source = foldl cell [] <<< toCharArray <$> split (Pattern "/") source
  where
  cell row = case _ of
    '*' -> fromMaybe row (Array.modifyAt (Array.length row - 1) _ { marked = true } row)
    '・' -> Array.snoc row { letter: Nothing, marked: false }
    letter -> Array.snoc row { letter: Just (singleton letter), marked: false }

-- | ルールの要点を1行にする。
summary :: Text -> Rules -> Settings -> String
summary text rules settings = joinWith " / "
  [ controlText text settings.control
  , text.board <> " " <> boardText text settings.board <> " " <> shapeText text rules settings.shape
  , text.refill <> " " <> refillText text settings.refill
  , text.timeLimit <> " " <> timeLimitText text settings.timeLimitSeconds
  , text.hints <> " " <> hintsText text settings.hints
  , text.minWordLength <> " " <> minWordLengthText text (minWordLength rules settings)
  ]

rejectionText :: Text -> Setup -> Rejection -> String
rejectionText text setup = case _ of
  NotInDictionary word -> fill text.notInDictionary [ Tuple "word" word ]
  AlreadyUsed word -> fill text.alreadyUsed [ Tuple "word" word ]
  InvalidPath TooShort -> fill text.tooShort [ Tuple "count" (show (minWordLength setup.rules setup.settings)) ]
  InvalidPath TooLong -> fill text.tooLong [ Tuple "count" (show setup.rules.maxWordLength) ]
  InvalidPath _ -> text.invalidPath
  NotNeighbours -> text.notNeighbours
  NoWord -> text.noWord
  CannotPlace -> text.occupied
