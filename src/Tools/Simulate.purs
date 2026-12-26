-- | 自動で何度も遊び、必ず終わるか、何手かかるか、何点になるかを測る。
-- | 使い方: npm run simulate -- <trace|swap|place> <回数> [最初の種]
module Tools.Simulate (main) where

import Prelude

import Core.Board (gaps)
import Core.Config (Amount(..), Control(..), configPaths, describeError, freeLetters, parseConfig)
import Core.Dictionary (parse)
import Core.Dictionary as Dictionary
import Core.Game (Game, Move)
import Core.Game as Game
import Core.Mode.Swap as Swap
import Core.Random (Gen, below, fromSeed)
import Core.Search (paths)
import Core.State (isNew, lengths)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (maximum, minimum, sum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Set as Set
import Data.String (joinWith)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile)
import Node.Process (argv)

type Result = { moves :: Int, words :: Int, score :: Int, ended :: Boolean }

main :: Effect Unit
main = do
  args <- Array.drop 2 <$> argv
  control <- case args !! 0 of
    Just "trace" -> pure Trace
    Just "swap" -> pure Swap
    Just "place" -> pure Place
    _ -> throw "操作(trace、swap、place)を書いてください"
  let
    count = fromMaybe 100 (args !! 1 >>= Int.fromString)
    first = fromMaybe 1 (args !! 2 >>= Int.fromString)
    shape = args !! 3
    size = args !! 4 >>= Int.fromString
    refill = args !! 5 >>= Int.fromString
  rules <- read configPaths.rules
  tiles <- read configPaths.tiles
  ui <- read configPaths.ui
  text <- read configPaths.text
  info <- read configPaths.dictionary
  backgrounds <- read configPaths.backgrounds
  designs <- read configPaths.designs
  sound <- read configPaths.sound
  config <- either (throw <<< joinWith "\n" <<< map describeError) pure
    (parseConfig { rules, tiles, ui, text, dictionary: info, backgrounds, designs, sound })
  source <- read config.dictionary.wordList
  dictionary <- either (throw <<< Dictionary.describeError) pure (parse config.tiles source)
  let
    setup =
      { rules: config.rules
      , settings: config.rules.defaults
          { control = control
          , shape = if shape == Just "rectangle" then Nothing else shape
          , board = fromMaybe config.rules.defaults.board (size >>= (config.rules.choices.board !! _))
          , refill = maybe config.rules.defaults.refill Limited refill
          }
      , tiles: config.tiles
      , dictionary
      , easy: Set.empty
      }
    results = map (\seed -> run (Game.start setup seed) (fromSeed (seed + 1))) (Array.range first (first + count - 1))
  log ("終わった回数 " <> show (Array.length (Array.filter _.ended results)) <> "/" <> show count)
  report "手数" (map _.moves results)
  report "単語" (map _.words results)
  report "得点" (map _.score results)
  where
  read path = readTextFile UTF8 ("public/" <> path)
  report name values = log
    ( name <> " 平均 " <> show (sum values / max 1 (Array.length values))
        <> "、最小 "
        <> show (fromMaybe 0 (minimum values))
        <> "、最大 "
        <> show (fromMaybe 0 (maximum values))
    )

-- | 終わらない場合に備え、手数に限りを付ける。
run :: Game -> Gen -> Result
run = go 0
  where
  go :: Int -> Game -> Gen -> Result
  go moves game gen
    | Game.movesLeft game == 0 = result moves game true
    | moves >= 1000 = result moves game false
    | otherwise =
        let
          Tuple move next = choose game gen
        in
          case move of
            Nothing -> result moves game false
            Just chosen -> case Game.play chosen game of
              Left _ -> result moves game false
              Right events -> go (moves + 1) (Game.final events game) next

  result moves { state } ended = { moves, words: Array.length state.made, score: state.score, ended }

-- | できる手を1つ、無作為に選ぶ。
choose :: Game -> Gen -> Tuple (Maybe Move) Gen
choose { setup, state } gen = case setup.settings.control of
  Trace -> pick (map Game.Trace (paths (lengths setup) setup.dictionary (isNew setup state) state.board)) gen
  Swap -> pick (map (\(Tuple a b) -> Game.Swap a b) (Swap.swaps setup state)) gen
  Place | freeLetters setup.settings -> pick (Game.Write <$> map _.letter setup.tiles.tiles <*> gaps state.board) gen
  Place -> pick (Game.Place <$> map _.id state.hand <*> gaps state.board) gen
  where
  pick :: Array Move -> Gen -> Tuple (Maybe Move) Gen
  pick moves source =
    let
      Tuple index next = below (Array.length moves) source
    in
      Tuple (moves !! index) next
