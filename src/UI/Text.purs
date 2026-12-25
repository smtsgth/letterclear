-- | 設定ファイルの文言を画面に出す文にする。
module UI.Text
  ( boardText
  , controlText
  , fill
  , minWordLengthText
  , refillText
  , rejectionText
  , summary
  ) where

import Prelude

import Core.Config (Amount(..), BoardSize, Control(..), Rules, Settings, Text, minWordLength)
import Core.Path (PathProblem(..))
import Core.State (Rejection(..), Setup)
import Data.Foldable (foldl)
import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll)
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
  Unlimited -> text.refillUnlimited

boardText :: Text -> BoardSize -> String
boardText text { columns, rows } =
  fill text.boardSize [ Tuple "columns" (show columns), Tuple "rows" (show rows) ]

minWordLengthText :: Text -> Int -> String
minWordLengthText text count = fill text.minWordLengthCount [ Tuple "count" (show count) ]

-- | ルールの要点を1行にする。
summary :: Text -> Rules -> Settings -> String
summary text rules settings = joinWith " / "
  [ controlText text settings.control
  , text.board <> " " <> boardText text settings.board
  , text.refill <> " " <> refillText text settings.refill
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
