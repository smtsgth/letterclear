-- | プレイ画面。
module UI.Play
  ( Input
  , component
  ) where

import Prelude

import App.Load (Loaded)
import Core.Board (Placed, placed, tileAt)
import Core.Config (Amount(..), Text)
import Core.Game (Event(..), Game, Rejection(..), Setup)
import Core.Game as Game
import Core.Path (Path, PathProblem(..))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll)
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple (Tuple(..))
import Effect.Aff (delay)
import Effect.Aff.Class (class MonadAff)
import Effect.Random (randomInt)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML.Properties as HP
import UI.Geometry (Box, Point, cellAt, cellsBetween)
import UI.Gesture (Gesture)
import UI.Gesture as Gesture
import Web.DOM.Element (getBoundingClientRect)
import Web.Event.Event (Event, EventType(..)) as Web
import Web.HTML.HTMLElement as HTMLElement
import Web.UIEvent.MouseEvent as MouseEvent

type Input = { loaded :: Loaded, seed :: Int }

-- | Idle 以外の間は、駒の操作を受け付けない。
data Phase
  = Idle
  | Shaking Path
  | Vanishing (Array Int)
  | Falling

derive instance Eq Phase

type State =
  { loaded :: Loaded
  , game :: Game
  , gesture :: Gesture
  , lastPoint :: Maybe Point
  , phase :: Phase
  , message :: String
  }

data Action
  = Press Web.Event
  | Move Web.Event
  | Release
  | Cancel
  | Restart

component :: forall query output m. MonadAff m => H.Component query Input output m
component = H.mkComponent
  { initialState
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction }
  }

initialState :: Input -> State
initialState { loaded, seed } =
  { loaded
  , game: Game.start setup seed
  , gesture: Gesture.idle
  , lastPoint: Nothing
  , phase: Idle
  , message: loaded.config.text.guide
  }
  where
  setup :: Setup
  setup =
    { rules: loaded.config.rules
    , settings: loaded.config.rules.defaults
    , tiles: loaded.config.tiles
    , dictionary: loaded.dictionary
    }

boardRef :: H.RefLabel
boardRef = H.RefLabel "board"

render :: forall slots m. State -> H.ComponentHTML Action slots m
render state =
  HH.div
    [ HP.class_ (H.ClassName "app")
    , HP.style variables
    , HE.handler (Web.EventType "pointerdown") Press
    , HE.handler (Web.EventType "pointermove") Move
    , HE.handler (Web.EventType "pointerup") (const Release)
    , HE.handler (Web.EventType "pointercancel") (const Cancel)
    ]
    [ HH.header_
        [ HH.h1_ [ HH.text text.title ]
        , HH.dl_
            [ HH.dd [ HP.id "score" ] [ HH.text (fill text.score [ Tuple "points" (show game.score) ]) ]
            , HH.dd_ [ HH.text (fill text.wordCount [ Tuple "count" (show (Array.length game.made)) ]) ]
            , HH.dd [ HP.id "refill" ] [ HH.text refillText ]
            ]
        ]
    , HH.div [ HP.id "word" ] [ HH.text (joinWith "" (letters selection)) ]
    , HH.p [ HP.id "message", HP.attr (HH.AttrName "role") "status" ] [ HH.text state.message ]
    , HH.div
        [ HP.id "board"
        , HP.ref boardRef
        , HP.classes (if isShaking then [ H.ClassName "shaking" ] else [])
        ]
        [ HK.div [ HP.id "tiles" ] (map tile (Array.sortWith _.tile.id (placed game.board))) ]
    , HH.button
        [ HP.id "restart", HP.disabled (state.phase /= Idle), HE.onClick (const Restart) ]
        [ HH.text text.restart ]
    ]
  where
  { text, ui } = state.loaded.config
  game = state.game.state
  size = state.game.setup.settings.board

  isShaking = case state.phase of
    Shaking _ -> true
    _ -> false

  selection = case state.phase of
    Shaking path -> path
    _ -> state.gesture.selection

  letters = Array.mapMaybe (map _.letter <<< tileAt game.board)

  refillText = case game.supply.remaining of
    Limited n -> fill text.refillLeft [ Tuple "count" (show n) ]
    Unlimited -> text.refillUnlimited

  variables = joinWith ";"
    [ "--columns:" <> show size.columns
    , "--rows:" <> show size.rows
    , "--min-tile:" <> show ui.minTilePx <> "px"
    , "--max-tile:" <> show ui.maxTilePx <> "px"
    , "--vanish:" <> show ui.vanishMs <> "ms"
    , "--fall:" <> show ui.fallMs <> "ms"
    , "--shake:" <> show ui.shakeMs <> "ms"
    ]

  tile :: Placed -> Tuple String (H.ComponentHTML Action slots m)
  tile { tile: { id, letter }, pos } = Tuple (show id) $
    HH.div
      [ HP.classes (map H.ClassName ([ "tile" ] <> selected <> vanishing))
      , HP.style ("--column:" <> show pos.column <> ";--row:" <> show pos.row)
      , HP.attr (HH.AttrName "data-column") (show pos.column)
      , HP.attr (HH.AttrName "data-row") (show pos.row)
      ]
      [ HH.span_ [ HH.text letter ] ]
    where
    selected = if Array.elem pos selection || state.gesture.pressed == Just pos then [ "selected" ] else []
    vanishing = case state.phase of
      Vanishing ids | Array.elem id ids -> [ "vanishing" ]
      _ -> []

-- | 文言の {名前} を値に置き換える。
fill :: String -> Array (Tuple String String) -> String
fill = foldl \text (Tuple name value) -> replaceAll (Pattern ("{" <> name <> "}")) (Replacement value) text

handleAction :: forall slots output m. MonadAff m => Action -> H.HalogenM State Action slots output m Unit
handleAction = case _ of
  Press event -> whenIdle \state -> withPointer event \pointer ->
    when (pointer.button == 0) do
      pos <- locate (\box -> cellAt state.loaded.config.ui.hitRadius state.game.setup.settings.board box pointer.point)
      H.modify_ _ { gesture = Gesture.press (occupied state pos) state.gesture, lastPoint = Just pointer.point }

  Move event -> whenIdle \state -> withPointer event \pointer -> case state.lastPoint of
    Nothing -> pure unit
    Just from
      -- 画面の外でボタンを離したとき
      | pointer.buttons == 0 -> handleAction Cancel
      | otherwise -> do
          cells <- locate \box -> Just
            (cellsBetween state.loaded.config.ui.hitRadius state.game.setup.settings.board box from pointer.point)
          let
            tiles = Array.filter (\pos -> tileAt state.game.state.board pos /= Nothing) (join (Array.fromFoldable cells))
          H.modify_ _
            { gesture = foldl (flip Gesture.move) state.gesture tiles, lastPoint = Just pointer.point }

  Release -> whenIdle \state -> do
    let outcome = Gesture.release state.gesture
    H.modify_ _ { gesture = outcome.gesture, lastPoint = Nothing }
    case outcome.submit of
      Nothing -> pure unit
      Just path -> submit path

  Cancel -> H.modify_ \s -> s { gesture = Gesture.cancel s.gesture, lastPoint = Nothing }

  Restart -> whenIdle \state -> do
    seed <- H.liftEffect newSeed
    H.put (initialState { loaded: state.loaded, seed })

  where
  occupied state pos = pos >>= \p -> p <$ tileAt state.game.state.board p
  newSeed = randomInt 0 2147483647

whenIdle :: forall slots output m. (State -> H.HalogenM State Action slots output m Unit) -> H.HalogenM State Action slots output m Unit
whenIdle run = do
  state <- H.get
  when (state.phase == Idle) (run state)

withPointer
  :: forall slots output m
   . Web.Event
  -> ({ point :: Point, button :: Int, buttons :: Int } -> H.HalogenM State Action slots output m Unit)
  -> H.HalogenM State Action slots output m Unit
withPointer event run = case MouseEvent.fromEvent event of
  Nothing -> pure unit
  Just mouse -> run
    { point: { x: Int.toNumber (MouseEvent.clientX mouse), y: Int.toNumber (MouseEvent.clientY mouse) }
    , button: MouseEvent.button mouse
    , buttons: MouseEvent.buttons mouse
    }

-- | 盤面の今の位置を調べて使う。
locate
  :: forall a slots output m
   . MonadAff m
  => (Box -> Maybe a)
  -> H.HalogenM State Action slots output m (Maybe a)
locate use = H.getHTMLElementRef boardRef >>= case _ of
  Nothing -> pure Nothing
  Just element -> do
    rect <- H.liftEffect (getBoundingClientRect (HTMLElement.toElement element))
    pure (use { left: rect.left, bottom: rect.bottom, width: rect.width })

submit :: forall slots output m. MonadAff m => Path -> H.HalogenM State Action slots output m Unit
submit path = do
  state <- H.get
  let { text, ui } = state.loaded.config
  case Game.play path state.game of
    Left rejection -> do
      H.modify_ _ { phase = Shaking path, message = explain text state.game.setup rejection }
      wait ui.shakeMs
    Right { game, events } -> do
      for_ events case _ of
        Made made -> H.modify_ _
          { message = fill text.made [ Tuple "word" made.word, Tuple "points" (show made.points) ] }
        Removed ids -> do
          H.modify_ _ { phase = Vanishing ids }
          wait ui.vanishMs
        Added _ -> do
          H.modify_ _ { phase = Falling, game = game }
          wait ui.fallMs
  H.modify_ _ { phase = Idle }
  where
  wait ms = H.liftAff (delay (Milliseconds (Int.toNumber ms)))

explain :: Text -> Setup -> Rejection -> String
explain text setup = case _ of
  NotInDictionary word -> fill text.notInDictionary [ Tuple "word" word ]
  AlreadyUsed word -> fill text.alreadyUsed [ Tuple "word" word ]
  InvalidPath TooShort -> fill text.tooShort [ Tuple "count" (show setup.settings.minWordLength) ]
  InvalidPath TooLong -> fill text.tooLong [ Tuple "count" (show setup.rules.maxWordLength) ]
  InvalidPath _ -> text.invalidPath
