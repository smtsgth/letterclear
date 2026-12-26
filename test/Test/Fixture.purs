-- | テストで使う小さな部品。
module Test.Fixture
  ( boardOf
  , drawn
  , failLeft
  , readSources
  , setupWith
  , shipped
  ) where

import Prelude

import Core.Board (Board, exists, tileAt)
import Core.Config (Config, Sources, Tiles, configPaths, parseConfig)
import Core.Dictionary (parse)
import Core.State (Setup)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either, either)
import Data.Maybe (Maybe(..), maybe)
import Data.Set as Set
import Data.String (joinWith)
import Data.String.CodePoints as String
import Effect.Aff (Aff)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Exception (throw)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile)

-- | 同梱している設定ファイルの中身。
readSources :: Aff Sources
readSources = liftEffect ado
  rules <- read configPaths.rules
  tiles <- read configPaths.tiles
  ui <- read configPaths.ui
  text <- read configPaths.text
  dictionary <- read configPaths.dictionary
  backgrounds <- read configPaths.backgrounds
  designs <- read configPaths.designs
  sound <- read configPaths.sound
  in { rules, tiles, ui, text, dictionary, backgrounds, designs, sound }
  where
  read path = readTextFile UTF8 ("public/" <> path)

shipped :: Aff Config
shipped = readSources >>= parseConfig >>> failLeft

failLeft :: forall m e a. MonadEffect m => Show e => Either e a -> m a
failLeft = either (liftEffect <<< throw <<< show) pure

setupWith :: Tiles -> Config -> Array String -> Aff Setup
setupWith tiles config list = do
  dictionary <- failLeft (parse tiles (joinWith "\n" list))
  pure { rules: config.rules, settings: config.rules.defaults, tiles, dictionary, easy: Set.empty }

-- | 上の段から順に書いた文字で盤面を作る。空きは「.」、欠けは「×」で書く。
boardOf :: Array String -> Board
boardOf lines =
  { size: { columns, rows: Array.length lines }
  , missing: do
      row <- Array.range 0 (Array.length lines - 1)
      column <- Array.range 0 (columns - 1)
      if letterAt column (Array.reverse lines !! row) == Just "×" then [ { column, row } ] else []
  , columns: Array.range 0 (columns - 1) <#> \column ->
      Array.mapWithIndex (tile column) (Array.reverse lines)
  }
  where
  letterAt column line = String.singleton <$> (line >>= \letters -> String.toCodePointArray letters !! column)

  columns = maybe 0 String.length (Array.head lines)

  tile column row line = case letterAt column (Just line) of
    Just letter | letter /= "." && letter /= "×" -> Just { id: row * columns + column, letter }
    _ -> Nothing

-- | boardOf の逆。
drawn :: Board -> Array String
drawn board = Array.range (board.size.rows - 1) 0 <#> \row ->
  joinWith "" (Array.range 0 (board.size.columns - 1) <#> \column -> maybe (if exists board { column, row } then "." else "×") _.letter (tileAt board { column, row }))
