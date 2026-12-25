-- | タイトルとルールの設定。プレイ画面との行き来も受け持つ。
module UI.App (component) where

import Prelude

import App.Load (Loaded)
import Core.Config (Amount(..), Control(..), Settings, minWordLength)
import Data.Tuple (Tuple(..))
import Data.Array as Array
import Effect.Aff.Class (class MonadAff)
import Effect.Random (randomInt)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Type.Proxy (Proxy(..))
import UI.Play as Play
import UI.Text (boardText, controlText, fill, minWordLengthText, refillText, summary)

data Screen
  = Title
  | EditRules
  | Playing Int

type State = { loaded :: Loaded, settings :: Settings, screen :: Screen }

data Action
  = Start
  | OpenRules
  | CloseRules
  | Choose Settings
  | FromPlay Play.Output

type Slots = (play :: forall query. H.Slot query Play.Output Unit)

component :: forall query output m. MonadAff m => H.Component query Loaded output m
component = H.mkComponent
  { initialState: \loaded -> { loaded, settings: loaded.config.rules.defaults, screen: Title }
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction }
  }

render :: forall m. MonadAff m => State -> H.ComponentHTML Action Slots m
render { loaded, settings, screen } = case screen of
  Playing seed ->
    HH.slot (Proxy :: Proxy "play") unit Play.component
      { setup: { rules, settings, tiles: loaded.config.tiles, dictionary: loaded.dictionary }
      , text
      , ui: loaded.config.ui
      , seed
      }
      FromPlay
  Title -> title []
  EditRules -> title [ rulesPanel ]
  where
  { rules, text } = loaded.config
  { choices } = rules

  title extra =
    HH.main_
      ( [ HH.h1_ [ HH.text text.title ]
        , HH.p [ HP.id "summary" ] [ HH.text (summary text rules settings) ]
        , HH.button [ HP.id "start", HE.onClick (const Start) ] [ HH.text text.start ]
        , HH.button [ HP.id "open-rules", HE.onClick (const OpenRules) ] [ HH.text text.openRules ]
        ] <> extra
      )

  rulesPanel =
    HH.div [ HP.class_ (H.ClassName "cover") ]
      [ HH.div [ HP.class_ (H.ClassName "panel"), HP.attr (HH.AttrName "role") "dialog" ]
          [ HH.h2_ [ HH.text text.rulesHeading ]
          , choice "control" text.control choices.control (controlText text) _.control _ { control = _ }
          -- 制限時間がないと終わらないので、補充の無制限は選べない
          , choice "refill" text.refill (Array.filter (_ /= Unlimited) choices.refill) (refillText text) _.refill _ { refill = _ }
          , choice "board" text.board choices.board (boardText text) _.board _ { board = _ }
          , case settings.control of
              Trace -> choice "min-word-length" text.minWordLength choices.minWordLength (minWordLengthText text) _.minWordLength _ { minWordLength = _ }
              _ -> HH.fieldset_
                [ HH.legend_ [ HH.text text.minWordLength ]
                , HH.p_ [ HH.text (fill text.minWordLengthFixed [ Tuple "count" (show (minWordLength rules settings)) ]) ]
                ]
          , HH.footer_
              [ HH.button [ HP.id "reset-rules", HE.onClick (const (Choose rules.defaults)) ] [ HH.text text.resetRules ]
              , HH.button [ HP.id "close-rules", HE.onClick (const CloseRules) ] [ HH.text text.closeRules ]
              ]
          ]
      ]

  choice
    :: forall a slots
     . Eq a
    => String
    -> String
    -> Array a
    -> (a -> String)
    -> (Settings -> a)
    -> (Settings -> a -> Settings)
    -> HH.HTML slots Action
  choice name label options describe get set =
    HH.fieldset_
      ( [ HH.legend_ [ HH.text label ] ] <> map
          ( \option -> HH.label_
              [ HH.input
                  [ HP.type_ HP.InputRadio
                  , HP.name name
                  , HP.checked (get settings == option)
                  , HE.onChange (const (Choose (set settings option)))
                  ]
              , HH.span_ [ HH.text (describe option) ]
              ]
          )
          options
      )

handleAction :: forall output m. MonadAff m => Action -> H.HalogenM State Action Slots output m Unit
handleAction = case _ of
  Start -> do
    seed <- H.liftEffect (randomInt 0 2147483647)
    H.modify_ _ { screen = Playing seed }
  OpenRules -> H.modify_ _ { screen = EditRules }
  CloseRules -> H.modify_ _ { screen = Title }
  Choose settings -> H.modify_ _ { settings = settings }
  FromPlay Play.ToTitle -> H.modify_ _ { screen = Title }
