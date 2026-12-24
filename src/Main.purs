module Main (main) where

import Prelude

import App.Load (load)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Class (liftEffect)
import Effect.Random (randomInt)
import Halogen as H
import Halogen.Aff as HA
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen.VDom.Driver (runUI)
import UI.Play as Play

main :: Effect Unit
main = HA.runHalogenAff do
  body <- HA.awaitBody
  load >>= case _ of
    Left problems -> void (runUI (failure problems) unit body)
    Right loaded -> do
      seed <- liftEffect (randomInt 0 2147483647)
      void (runUI Play.component { loaded, seed } body)

-- | 設定を読めないときは、ゲームを始めずに理由を出す。
failure :: forall query input output m. Array String -> H.Component query input output m
failure problems = H.mkComponent
  { initialState: const unit
  , render: \_ -> HH.div [ HP.id "failure", HP.attr (HH.AttrName "role") "alert" ]
      [ HH.h1_ [ HH.text "設定を読み込めませんでした" ]
      , HH.ul_ (map (\problem -> HH.li_ [ HH.text problem ]) problems)
      ]
  , eval: H.mkEval H.defaultEval { initialize = Nothing :: Maybe Unit }
  }
