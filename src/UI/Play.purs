-- | プレイ画面と、終わった後の結果。
module UI.Play
  ( Input
  , Output(..)
  , component
  ) where

import Prelude

import Core.Board (Placed, Pos, Tile, placed, tileAt)
import Core.Config (Amount(..), BoardSize, Control, Text, Ui)
import Core.Config as Config
import Core.Game (Game, Move(..))
import Core.Game as Game
import Core.Mode.Swap (swapped)
import Core.State (Event(..), Rejection(..), Setup)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String (joinWith)
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple (Tuple(..))
import Effect.Aff (delay)
import Effect.Aff.Class (class MonadAff)
import Effect.Random (randomInt)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import UI.Geometry (Box, Point, cellAt, cellsBetween)
import UI.Gesture (Gesture)
import UI.Gesture as Gesture
import UI.Text (fill, rejectionText)
import Web.DOM.Element (getBoundingClientRect)
import Web.Event.Event (Event, EventType(..)) as Web
import Web.HTML.HTMLElement as HTMLElement
import Web.UIEvent.MouseEvent as MouseEvent

type Input = { setup :: Setup, text :: Text, ui :: Ui, seed :: Int }

data Output = ToTitle

-- | Idle 以外の間は、駒の操作を受け付けない。
data Phase
  = Idle
  | Moving
  | Shaking (Array Pos)
  | Vanishing (Array Int)
  | Asking Question
  | Over End

derive instance Eq Phase

data Question = AskRestart | AskQuit

derive instance Eq Question

data End = NoMoves | ByPlayer

derive instance Eq End

-- | 手持ちから選んだ駒。at は、押したまま動かしている間の指の位置。
type Held = { id :: Int, at :: Maybe Point }

type State =
  { setup :: Setup
  , text :: Text
  , ui :: Ui
  , game :: Game
  , movesLeft :: Int
  , gesture :: Gesture
  , held :: Maybe Held
  , lastPoint :: Maybe Point
  , phase :: Phase
  , message :: String
  }

data Action
  = Press Web.Event
  | Move Web.Event
  | Release Web.Event
  | Cancel
  | Ask Question
  | Dismiss
  | Restart
  | Quit
  | Leave

component :: forall query m. MonadAff m => H.Component query Input Output m
component = H.mkComponent
  { initialState
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction }
  }

initialState :: Input -> State
initialState { setup, text, ui, seed } =
  { setup
  , text
  , ui
  , game
  , movesLeft
  , gesture: Gesture.idle
  , held: Nothing
  , lastPoint: Nothing
  , phase: if movesLeft == 0 then Over NoMoves else Idle
  , message: case setup.settings.control of
      Config.Trace -> text.hintTrace
      Config.Swap -> text.hintSwap
      Config.Place -> text.hintPlace
  }
  where
  game = Game.start setup seed
  movesLeft = Game.movesLeft game

boardRef :: H.RefLabel
boardRef = H.RefLabel "board"

handRef :: H.RefLabel
handRef = H.RefLabel "hand"

-- | 手持ちは、横1段の盤面とみなして場所を調べる。
handSize :: Setup -> BoardSize
handSize setup = { columns: setup.rules.modes.place.handSize, rows: 1 }

render :: forall slots m. State -> H.ComponentHTML Action slots m
render state =
  HH.div
    [ HP.class_ (H.ClassName "play")
    , HP.style variables
    , HE.handler (Web.EventType "pointerdown") Press
    , HE.handler (Web.EventType "pointermove") Move
    , HE.handler (Web.EventType "pointerup") Release
    , HE.handler (Web.EventType "pointercancel") (const Cancel)
    ]
    [ HH.header_
        [ HH.p [ HP.id "score" ] [ HH.text (scoreText game.score) ]
        , HH.dl_
            [ HH.dd_ [ HH.text (fill text.wordCount [ Tuple "count" (show (Array.length game.made)) ]) ]
            , HH.dd [ HP.id "refill" ] [ HH.text supplyText ]
            ]
        ]
    , HH.div [ HP.id "word" ] [ HH.text (joinWith "" (letters selection)) ]
    , HH.p [ HP.id "message", HP.attr (HH.AttrName "role") "status" ] [ HH.text state.message ]
    , HH.div
        [ HP.id "board"
        , HP.ref boardRef
        , HP.classes (map H.ClassName ([ controlClass control ] <> if isShaking then [ "shaking" ] else []))
        ]
        [ HK.div [ HP.id "tiles" ] (map tile (Array.sortWith _.tile.id (placed game.board))) ]
    , case control of
        Config.Place -> HH.div [ HP.id "hand", HP.ref handRef ] (map handTile game.hand)
        _ -> HH.p [ HP.id "left" ] [ HH.text leftText ]
    , HH.footer_
        [ button "restart" (Ask AskRestart) text.restart
        , button "quit" (Ask AskQuit) text.quit
        ]
    , case state.phase of
        Asking question -> dialog
          [ HH.p_ [ HH.text (questionText question) ]
          , HH.footer_
              [ HH.button [ HP.id "yes", HE.onClick (const (answer question)) ] [ HH.text text.yes ]
              , HH.button [ HP.id "no", HE.onClick (const Dismiss) ] [ HH.text text.no ]
              ]
          ]
        Over end -> dialog (result end)
        _ -> HH.text ""
    ]
  where
  { text, ui, setup } = state
  control = setup.settings.control
  game = state.game.state
  size = game.board.size

  scoreText points = fill text.score [ Tuple "points" (show points) ]

  button id action label =
    HH.button [ HP.id id, HP.disabled (state.phase /= Idle), HE.onClick (const action) ] [ HH.text label ]

  dialog content =
    HH.div [ HP.class_ (H.ClassName "cover") ]
      [ HH.div [ HP.class_ (H.ClassName "panel"), HP.attr (HH.AttrName "role") "dialog" ] content ]

  questionText = case _ of
    AskRestart -> text.confirmRestart
    AskQuit -> text.confirmQuit

  answer = case _ of
    AskRestart -> Restart
    AskQuit -> Quit

  result end =
    [ HH.h2_ [ HH.text (if end == NoMoves then text.overHeading else text.quitHeading) ]
    , HH.p [ HP.id "result" ] [ HH.text (scoreText game.score) ]
    , if Array.null game.made then HH.p_ [ HH.text text.resultNoWords ]
      else HH.section_
        [ HH.h3_ [ HH.text text.resultWords ]
        , HH.ul_ (map (\made -> HH.li_ [ HH.span_ [ HH.text made.word ], HH.span_ [ HH.text (scoreText made.points) ] ]) game.made)
        ]
    , HH.footer_
        [ HH.button [ HP.id "again", HE.onClick (const Restart) ] [ HH.text text.again ]
        , HH.button [ HP.id "to-title", HE.onClick (const Leave) ] [ HH.text text.toTitle ]
        ]
    ]

  isShaking = case state.phase of
    Shaking _ -> true
    _ -> false

  selection = case state.phase of
    Shaking path -> path
    _ -> state.gesture.selection

  letters = Array.mapMaybe (map _.letter <<< tileAt game.board)

  supplyText = case game.supply.remaining of
    Limited n -> fill text.refillLeft [ Tuple "count" (show n) ]
    Unlimited -> text.refillUnlimited

  -- 知らない単語だけが残ったときにやめやすいよう、補充が尽きたら残りを示す
  leftText = case game.supply.remaining, control of
    Limited 0, Config.Trace -> fill text.wordsLeft [ Tuple "count" (show state.movesLeft) ]
    Limited 0, Config.Swap -> fill text.swapsLeft [ Tuple "count" (show state.movesLeft) ]
    _, _ -> ""

  variables = joinWith ";"
    [ "--columns:" <> show size.columns
    , "--rows:" <> show size.rows
    -- 縦に収める段の数。置く操作では、手持ちの1段が加わる
    , "--stack:" <> show (if control == Config.Place then size.rows + 1 else size.rows)
    , "--hand:" <> show (handSize setup).columns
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

  handTile :: Tile -> H.ComponentHTML Action slots m
  handTile { id, letter } =
    HH.div
      [ HP.classes (map H.ClassName ([ "hand-tile" ] <> if isHeld then [ "selected" ] else []))
      , HP.style (fromMaybe "" (follow <$> dragged))
      ]
      [ HH.span_ [ HH.text letter ] ]
    where
    isHeld = (_.id <$> state.held) == Just id
    dragged = if isHeld then state.held >>= _.at else Nothing
    follow point = "position:fixed;pointer-events:none;z-index:1;left:" <> show point.x <> "px;top:" <> show point.y
      <> "px;transform:translate(-50%,-50%)"

controlClass :: Control -> String
controlClass = case _ of
  Config.Trace -> "trace"
  Config.Swap -> "swap"
  Config.Place -> "place"

handleAction :: forall slots m. MonadAff m => Action -> H.HalogenM State Action slots Output m Unit
handleAction = case _ of
  Press event -> whenIdle \state -> withPointer event \pointer -> when (pointer.button == 0) do
    cell <- boardCell state pointer.point
    case state.setup.settings.control of
      Config.Place -> do
        slot <- locate handRef (cellAt wholeCell (handSize state.setup) <@> pointer.point)
        let
          picked = slot >>= \{ column } -> state.game.state.hand !! column
        H.modify_ _
          { held = case picked of
              Just { id } -> Just { id, at: Nothing }
              Nothing | isJust cell -> state.held
              Nothing -> Nothing
          }
      _ -> H.modify_ _ { gesture = Gesture.press (cell >>= occupied state) state.gesture }
    H.modify_ _ { lastPoint = Just pointer.point }

  Move event -> whenIdle \state -> withPointer event \pointer -> case state.lastPoint of
    Nothing -> pure unit
    Just from
      -- 画面の外でボタンを離したとき
      | pointer.buttons == 0 -> handleAction Cancel
      | otherwise -> do
          H.modify_ _ { lastPoint = Just pointer.point }
          case state.setup.settings.control of
            Config.Place -> H.modify_ _ { held = state.held <#> _ { at = Just pointer.point } }
            control -> do
              box <- locate boardRef Just
              let
                size = state.game.state.board.size
                passed = fromMaybe [] (box <#> \b -> cellsBetween state.ui.hitRadius size b from pointer.point)
                tiles = Array.mapMaybe (occupied state) passed
              if control == Config.Trace then
                H.modify_ _ { gesture = foldl (flip Gesture.move) state.gesture tiles }
              else do
                let
                  step outcome pos = if isJust outcome.swap then outcome else Gesture.swapMove pos outcome.gesture
                swapWith (foldl step { gesture: state.gesture, swap: Nothing } tiles)

  Release event -> whenIdle \state -> do
    H.modify_ _ { lastPoint = Nothing }
    case state.setup.settings.control of
      Config.Trace -> do
        let outcome = Gesture.release state.gesture
        H.modify_ _ { gesture = outcome.gesture }
        for_ outcome.submit \path -> play (Trace path)
      Config.Swap -> swapWith (Gesture.swapRelease state.gesture)
      Config.Place -> withPointer event \pointer -> for_ state.held \held -> do
        cell <- boardCell state pointer.point
        case cell of
          Just pos -> do
            H.modify_ _ { held = Nothing }
            play (Place held.id pos)
          -- 手持ちの上で離したら選んだまま、盤面の外まで引きずったら手持ちに戻す
          Nothing -> H.modify_ _ { held = Just held { at = Nothing } }

  Cancel -> H.modify_ \s -> s
    { gesture = Gesture.cancel s.gesture
    , held = s.held <#> _ { at = Nothing }
    , lastPoint = Nothing
    }

  Ask question -> whenIdle \_ -> H.modify_ _
    { phase = Asking question, gesture = Gesture.idle, held = Nothing, lastPoint = Nothing }
  Dismiss -> H.modify_ _ { phase = Idle }
  Quit -> H.modify_ _ { phase = Over ByPlayer }
  Leave -> H.raise ToTitle
  Restart -> do
    { setup, text, ui } <- H.get
    seed <- H.liftEffect (randomInt 0 2147483647)
    H.put (initialState { setup, text, ui, seed })
  where
  occupied state pos = pos <$ tileAt state.game.state.board pos

  -- なぞる操作では斜めに動きやすいよう角を避け、置く操作ではマス全体で受ける
  boardCell state point = locate boardRef (cellAt radius state.game.state.board.size <@> point)
    where
    radius = if state.setup.settings.control == Config.Place then wholeCell else state.ui.hitRadius

  wholeCell = 1.0

  swapWith { gesture, swap } = do
    H.modify_ _ { gesture = gesture }
    for_ swap \(Tuple a b) -> play (Swap a b)

whenIdle :: forall slots m. (State -> H.HalogenM State Action slots Output m Unit) -> H.HalogenM State Action slots Output m Unit
whenIdle run = do
  state <- H.get
  when (state.phase == Idle) (run state)

withPointer
  :: forall slots m
   . Web.Event
  -> ({ point :: Point, button :: Int, buttons :: Int } -> H.HalogenM State Action slots Output m Unit)
  -> H.HalogenM State Action slots Output m Unit
withPointer event run = for_ (MouseEvent.fromEvent event) \mouse -> run
  { point: { x: Int.toNumber (MouseEvent.clientX mouse), y: Int.toNumber (MouseEvent.clientY mouse) }
  , button: MouseEvent.button mouse
  , buttons: MouseEvent.buttons mouse
  }

-- | 要素の今の位置を調べて使う。
locate
  :: forall a slots m
   . MonadAff m
  => H.RefLabel
  -> (Box -> Maybe a)
  -> H.HalogenM State Action slots Output m (Maybe a)
locate label use = H.getHTMLElementRef label >>= case _ of
  Nothing -> pure Nothing
  Just element -> do
    rect <- H.liftEffect (getBoundingClientRect (HTMLElement.toElement element))
    pure (use { left: rect.left, bottom: rect.bottom, width: rect.width })

-- | 1手を試し、起きたことを順に見せる。
play :: forall slots m. MonadAff m => Move -> H.HalogenM State Action slots Output m Unit
play move = do
  { game, setup, text, ui } <- H.get
  let
    show' state = H.modify_ _ { game = game { state = state } }
  case Game.play move game of
    Left rejection -> do
      H.modify_ _ { message = rejectionText text setup rejection }
      case move, rejection of
        Trace path, _ -> do
          H.modify_ _ { phase = Shaking path }
          wait ui.shakeMs
        -- 入れ替わったところを見せてから戻す
        Swap a b, NoWord -> do
          H.modify_ _ { phase = Moving }
          show' game.state { board = swapped a b game.state.board }
          wait ui.moveMs
          show' game.state
          wait ui.moveMs
        _, _ -> pure unit
      H.modify_ _ { phase = Idle }
    Right events -> do
      for_ events case _ of
        Moved state -> do
          H.modify_ _ { phase = Moving }
          show' state
          wait ui.moveMs
        Cleared { made, ids } -> do
          H.modify_ _
            { phase = Vanishing ids
            , message = fill text.made [ Tuple "word" made.word, Tuple "points" (show made.points) ]
            }
          wait ui.vanishMs
        Settled state -> do
          H.modify_ _ { phase = Moving }
          show' state
          wait ui.fallMs
      movesLeft <- H.gets (Game.movesLeft <<< _.game)
      H.modify_ _ { movesLeft = movesLeft, phase = if movesLeft == 0 then Over NoMoves else Idle }
  where
  wait ms = H.liftAff (delay (Milliseconds (Int.toNumber ms)))
