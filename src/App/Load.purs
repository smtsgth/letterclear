-- | 設定ファイルと単語の一覧を読み込む。
module App.Load
  ( Background
  , Design
  , Loaded
  , load
  ) where

import Prelude

import Affjax.ResponseFormat as ResponseFormat
import Affjax.StatusCode (StatusCode(..))
import Affjax.Web as Affjax
import Control.Monad.Except (ExceptT(..), runExceptT, withExceptT)
import Core.Config (Config, configPaths, parseConfig)
import Core.Config as Config
import Core.Dictionary (Dictionary)
import Core.Dictionary as Dictionary
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.Maybe (maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String (Pattern(..), split)
import Data.Traversable (traverse)
import Effect.Aff (Aff)
import JSURI (encodeURIComponent)

type Loaded = { config :: Config, dictionary :: Dictionary, easy :: Set String, backgrounds :: Array Background, designs :: Array Design }

-- | css は、背景をそのまま塗るための指定。
type Background = { id :: String, name :: String, css :: String }

-- | face は、駒の面をそのまま塗るための指定。
type Design = { id :: String, name :: String, face :: String }

-- | 失敗したら、画面に出す文を返す。足りない値を黙って補うことはしない。
load :: Aff (Either (Array String) Loaded)
load = runExceptT do
  rules <- fetch configPaths.rules
  tiles <- fetch configPaths.tiles
  ui <- fetch configPaths.ui
  text <- fetch configPaths.text
  info <- fetch configPaths.dictionary
  backgrounds <- fetch configPaths.backgrounds
  designs <- fetch configPaths.designs
  sound <- fetch configPaths.sound
  config <- except (lmap (map Config.describeError) (parseConfig { rules, tiles, ui, text, dictionary: info, backgrounds, designs, sound }))
  let path = config.dictionary.wordList
  source <- fetch path
  dictionary <- except (lmap (\e -> [ path <> " の " <> Dictionary.describeError e ]) (Dictionary.parse config.tiles source))
  easy <- Set.fromFoldable <<< Array.filter (_ /= "") <<< split (Pattern "\n") <$> fetch config.dictionary.easyWordList
  painted <- traverse paint config.backgrounds
  designed <- traverse draw config.designs
  pure { config, dictionary, easy, backgrounds: painted, designs: designed }
  where
  paint { id, name, color, panel, image } = do
    picture <- maybe (pure "none") embed image
    pure { id, name, css: "--background:" <> color <> ";--panel:" <> panel <> ";--picture:" <> picture }

  draw { id, name, color, image } = do
    picture <- embed image
    pure { id, name, face: picture <> " center / 100% 100% " <> color }

  -- 選んだ後は通信なしで使えるよう、絵柄は中身ごと埋め込む
  embed path = do
    drawing <- fetch path
    pure (maybe "none" (\source -> "url(\"data:image/svg+xml," <> source <> "\")") (encodeURIComponent drawing))

  except :: forall a. Either (Array String) a -> ExceptT (Array String) Aff a
  except = ExceptT <<< pure

fetch :: String -> ExceptT (Array String) Aff String
fetch path = withExceptT Array.singleton $ ExceptT $ Affjax.get ResponseFormat.string path <#> case _ of
  Left _ -> Left (path <> " を読み込めません")
  Right { status: StatusCode status, body }
    | status == 200 -> Right body
    | otherwise -> Left (path <> " を読み込めません(状態 " <> show status <> ")")
