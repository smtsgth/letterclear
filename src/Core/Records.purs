-- | 得点の記録。ルールの設定の組み合わせごとに分ける。
module Core.Records
  ( Entry
  , Records
  , best
  , entryOf
  , for
  , insert
  ) where

import Prelude

import Core.Config (Rules, Settings, freeLetters, minWordLength)
import Core.State (State)
import Data.Argonaut.Core (caseJsonObject, fromObject, fromString, jsonNull, stringify)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Ord.Down (Down(..))
import Data.String.CodePoints as String
import Foreign.Object (Object)
import Foreign.Object as Object

type Entry = { score :: Int, date :: String, words :: Int, longest :: String }

type Records = Object (Array Entry)

-- | 操作によって最短の長さが決まるときは、選んだ値の違いで記録を分けない。
keyOf :: Rules -> Settings -> String
keyOf rules settings = stringify (caseJsonObject jsonNull (fromObject <<< dropShape <<< markFree) (encodeJson fixed))
  where
  fixed = settings { minWordLength = minWordLength rules settings }
  -- 配られた駒だけを置いていた頃の「補充なし」とは、条件が違うので分ける
  markFree = if freeLetters settings then Object.insert "letters" (fromString "free") else identity
  -- 形を選べるようにする前の記録も、長方形の記録として続ける
  dropShape = if settings.shape == Nothing then Object.delete "shape" else identity

for :: Rules -> Settings -> Records -> Array Entry
for rules settings records = fromMaybe [] (Object.lookup (keyOf rules settings) records)

best :: Rules -> Settings -> Records -> Maybe Int
best rules settings records = _.score <$> Array.head (for rules settings records)

-- | 得点の高い順に、決まった数だけ残す。同じ得点なら先の記録を上に置く。
insert :: Rules -> Settings -> Entry -> Records -> Records
insert rules settings entry records = Object.insert (keyOf rules settings) kept records
  where
  kept = Array.take rules.recordCount (Array.sortWith (Down <<< _.score) (Array.snoc (for rules settings records) entry))

entryOf :: String -> State -> Entry
entryOf date state =
  { score: state.score, date, words: Array.length state.made, longest: foldl longer "" (map _.word state.made) }
  where
  longer a b = if String.length b > String.length a then b else a
