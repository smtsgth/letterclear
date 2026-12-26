-- | SudachiDict の CSV から、判定用の単語の一覧を作る。
-- | 使い方: npm run dict -- <small_lex.csv> <core_lex.csv>
module Tools.Dict (main) where

import Prelude

import Core.Config (Config, configPaths, describeError, parseConfig)
import Core.Dictionary (normalize)
import Data.Array ((!!))
import Data.Array as Array
import Data.Char (fromCharCode, toCharCode)
import Data.Either (either)
import Data.Foldable (for_)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String (Pattern(..), joinWith, split)
import Data.String.CodePoints as String
import Data.String.CodeUnits as CodeUnits
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile, writeTextFile)
import Node.Process (argv)

main :: Effect Unit
main = do
  paths <- Array.drop 2 <$> argv
  when (Array.null paths) (throw "CSV の場所を書いてください")
  config <- readConfig
  excluded <- Set.fromFoldable <<< entries <$> readTextFile UTF8 "dict/exclude.txt"
  readings <- traverse (\path -> nounReadings <$> readTextFile UTF8 path) paths
  let
    found = Set.fromFoldable (Array.mapMaybe (playable config) (join readings))
    words = Set.toUnfoldable (Set.difference found excluded) :: Array String
  writeTextFile UTF8 ("public/" <> config.dictionary.wordList) (joinWith "\n" words <> "\n")
  log (show (Array.length words) <> "語")
  log "tiles.json の weight に使う、文字ごとの出てくる回数:"
  let counts = Map.fromFoldableWith (+) (words >>= letters >>> map (Tuple <@> 1))
  for_ config.tiles.tiles \{ letter } ->
    log ("    { \"letter\": \"" <> letter <> "\", \"weight\": " <> show (fromMaybe 0 (Map.lookup letter counts)) <> " },")

readConfig :: Effect Config
readConfig = do
  rules <- read configPaths.rules
  tiles <- read configPaths.tiles
  ui <- read configPaths.ui
  text <- read configPaths.text
  dictionary <- read configPaths.dictionary
  backgrounds <- read configPaths.backgrounds
  designs <- read configPaths.designs
  sound <- read configPaths.sound
  either (throw <<< joinWith "\n" <<< map describeError) pure (parseConfig { rules, tiles, ui, text, dictionary, backgrounds, designs, sound })
  where
  read path = readTextFile UTF8 ("public/" <> path)

-- | # で始まる行と空行を除く。
entries :: String -> Array String
entries = Array.filter (\line -> line /= "" && String.take 1 line /= "#") <<< split (Pattern "\n")

-- | 普通名詞の行から、読み(カタカナ)を取り出す。
nounReadings :: String -> Array String
nounReadings = Array.nub <<< Array.mapMaybe reading <<< split (Pattern "\n")
  where
  reading line =
    let
      fields = split (Pattern ",") line
    in
      if fields !! 5 == Just "名詞" && fields !! 6 == Just "普通名詞" then fields !! 11 else Nothing

letters :: String -> Array String
letters = map String.singleton <<< String.toCodePointArray

-- | 駒の文字だけで書け、長さが合う読みを、駒の並びに直す。
playable :: Config -> String -> Maybe String
playable config reading = if fits && known then Just word else Nothing
  where
  word = normalize config.tiles (hiragana reading)
  length = String.length word
  shortest = Array.foldl min config.rules.maxWordLength config.rules.choices.minWordLength
  fits = length >= shortest && length <= config.rules.maxWordLength
  available = Set.fromFoldable (map _.letter config.tiles.tiles)
  known = Array.all (Set.member <@> available) (letters word)

hiragana :: String -> String
hiragana = CodeUnits.fromCharArray <<< map convert <<< CodeUnits.toCharArray
  where
  convert char
    | char >= 'ァ' && char <= 'ヶ' = fromMaybe char (fromCharCode (toCharCode char - 0x60))
    | otherwise = char
