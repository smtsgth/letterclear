-- | 画面の上に重ねるもの。
module UI.Panel
  ( choice
  , dialog
  , howTo
  , level
  ) where

import Prelude

import Core.Config (Control(..), Rules, Settings, Text, freeLetters, minWordLength)
import Data.Int as Int
import Data.Maybe (fromMaybe, maybe)
import Data.Tuple (Tuple(..))
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import UI.Text (Cell, figure, fill)

-- | hides は、後ろの盤面を見えなくするとき。
dialog :: forall slots action. Boolean -> Array (HH.HTML slots action) -> HH.HTML slots action
dialog hides content =
  HH.div [ HP.classes (map H.ClassName ([ "cover" ] <> if hides then [ "opaque" ] else [])) ]
    [ HH.div [ HP.class_ (H.ClassName "panel"), HP.attr (HH.AttrName "role") "dialog" ] content ]

-- | 1つだけ選ぶ項目。note は、選べない値があるときの理由。
choice
  :: forall a slots action
   . Eq a
  => { name :: String
     , label :: String
     , options :: Array a
     , describe :: a -> String
     , enabled :: a -> Boolean
     , note :: String
     , current :: a
     , choose :: a -> action
     }
  -> HH.HTML slots action
choice { name, label, options, describe, enabled, note, current, choose } =
  HH.fieldset [ HP.id name ]
    ( [ HH.legend_ [ HH.text label ] ] <> map option options <>
        if note == "" then [] else [ HH.p [ HP.class_ (H.ClassName "small") ] [ HH.text note ] ]
    )
  where
  option value = HH.label_
    [ HH.input
        [ HP.type_ HP.InputRadio
        , HP.name name
        , HP.checked (current == value)
        , HP.disabled (not (enabled value))
        , HE.onChange (const (choose value))
        ]
    , HH.span_ [ HH.text (describe value) ]
    ]

-- | 0 から top までの段で音量を選ぶつまみ。done は、つまみを離したとき。
level
  :: forall slots action
   . { name :: String, label :: String, top :: Int, current :: Int, choose :: Int -> action, done :: action }
  -> HH.HTML slots action
level { name, label, top, current, choose, done } =
  HH.label [ HP.class_ (H.ClassName "level") ]
    [ HH.span_ [ HH.text label ]
    , HH.span [ HP.attr (HH.AttrName "aria-hidden") "true" ] [ HH.text (show current) ]
    , HH.input
        [ HP.type_ HP.InputRange
        , HP.id name
        , HP.min 0.0
        , HP.max (Int.toNumber top)
        , HP.value (show current)
        , HE.onValueInput (choose <<< fromMaybe current <<< Int.fromString)
        , HE.onChange (const done)
        ]
    ]

-- | 選んでいる操作の遊び方。
howTo :: forall slots action. Text -> Rules -> Settings -> Array (HH.HTML slots action)
howTo text rules settings = [ HH.h2_ [ HH.text text.howTo ] ] <> steps <> [ paragraph text.howToSmall, paragraph ending ]
  where
  steps = case settings.control of
    Trace -> [ paragraph text.howToTrace, change text.figureTraceBefore text.figureTraceAfter ] <> falling
    Swap -> [ paragraph (counted text.howToSwap), change text.figureSwapBefore text.figureSwapAfter ] <> falling
    Place | freeLetters settings -> [ paragraph (counted text.howToWrite), change text.figurePlaceBefore text.figurePlaceAfter ]
    Place -> [ paragraph (counted text.howToPlace), change text.figurePlaceBefore text.figurePlaceAfter, paragraph text.howToHand ]

  falling = [ paragraph text.howToFall, change text.figureFallBefore text.figureFallAfter ]
  ending = if freeLetters settings then text.howToEndWrite else if settings.control == Place then text.howToEndPlace else text.howToEnd
  counted template = fill template [ Tuple "count" (show (minWordLength rules settings)) ]
  paragraph words = HH.p_ [ HH.text words ]

  change before after =
    HH.div [ HP.class_ (H.ClassName "figure"), HP.attr (HH.AttrName "aria-hidden") "true" ]
      [ grid before, HH.span_ [ HH.text "→" ], grid after ]
  grid source = HH.div_ (map (HH.div_ <<< map cell) (figure source))

  cell :: Cell -> HH.HTML slots action
  cell { letter, marked } =
    HH.i [ HP.classes (map H.ClassName ((maybe [ "gap" ] (const []) letter) <> if marked then [ "marked" ] else [])) ]
      [ HH.text (maybe "" identity letter) ]
