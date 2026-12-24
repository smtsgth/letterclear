-- | 単語の一覧。並べ替え済みの配列を二分探索する。
module Core.Dictionary
  ( Dictionary
  , DictionaryError(..)
  , contains
  , describeError
  , hasPrefix
  , normalize
  , parse
  , words
  ) where

import Prelude

import Core.Config (Tiles)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), joinWith, split, stripPrefix)
import Data.String.CodePoints as String
import Data.Tuple (Tuple(..))
import Foreign.Object as Object

newtype Dictionary = Dictionary (Array String)

-- | 数は、一覧の何行目かを表す。
data DictionaryError
  = Empty
  | OutOfOrder Int
  | UnknownLetter Int

derive instance Eq DictionaryError

instance Show DictionaryError where
  show = describeError

describeError :: DictionaryError -> String
describeError = case _ of
  Empty -> "単語が1つもありません"
  OutOfOrder line -> show line <> "行目: 並び順が違うか、前の行と同じ単語です"
  UnknownLetter line -> show line <> "行目: 駒にない文字があります"

words :: Dictionary -> Array String
words (Dictionary list) = list

-- | 小さい文字を、対応表に従って大きい文字に直す。
normalize :: Tiles -> String -> String
normalize { enlarge } word = joinWith "" (map large (letters word))
  where
  large letter = fromMaybe letter (Object.lookup letter enlarge)

letters :: String -> Array String
letters = map String.singleton <<< String.toCodePointArray

-- | 1行1語の一覧を読む。二分探索が誤らないよう、並び順も確かめる。
parse :: Tiles -> String -> Either DictionaryError Dictionary
parse tiles source
  | Array.null list = Left Empty
  | otherwise =
      case Array.findIndex identity outOfOrder, Array.findIndex unknown list of
        Just index, _ -> Left (OutOfOrder (index + 2))
        _, Just index -> Left (UnknownLetter (index + 1))
        _, _ -> Right (Dictionary list)
      where
      list = Array.filter (_ /= "") (split (Pattern "\n") source)
      outOfOrder = Array.zipWith (>=) list (Array.drop 1 list)
      known = Object.fromFoldable (map (\tile -> Tuple tile.letter unit) tiles.tiles)
      unknown word = Array.any (\letter -> not (Object.member letter known)) (letters word)

-- | 一覧の中で word 以上になる最初の位置。
lowerBound :: Array String -> String -> Int
lowerBound list word = go 0 (Array.length list)
  where
  go low high
    | low >= high = low
    | otherwise =
        let
          middle = (low + high) / 2
        in
          if maybe false (_ < word) (list !! middle) then go (middle + 1) high
          else go low middle

contains :: Dictionary -> String -> Boolean
contains (Dictionary list) word = list !! lowerBound list word == Just word

-- | word で始まる語があるか。word そのものも含む。
hasPrefix :: Dictionary -> String -> Boolean
hasPrefix (Dictionary list) word =
  isJust (list !! lowerBound list word >>= stripPrefix (Pattern word))
