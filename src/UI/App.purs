-- | タイトルとルールの設定。プレイ画面との行き来、重ねる画面、保存も受け持つ。
module UI.App (component) where

import Prelude

import App.Load (Loaded)
import App.Storage (Prefs, Saved)
import App.Storage as Storage
import Core.Config (Control(..), Settings, allowed, freeLetters, minWordLength, offers)
import Core.Records (Records)
import Core.Records as Records
import Core.Sound (Sound)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Int as Int
import Data.JSDate as JSDate
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (joinWith)
import Data.String.CodeUnits (singleton, toCharArray)
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff)
import Effect.Class (class MonadEffect)
import Effect.Random (randomInt)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Type.Proxy (Proxy(..))
import UI.Panel (choice, dialog, howTo, level)
import UI.Play as Play
import UI.Sound (followVisibility, playEffect, playMusic, setMusicVolume)
import UI.Text (boardText, controlText, entryText, fill, hintsText, minWordLengthText, refillText, shapeText, summary, timeLimitText)

data Screen
  = Title
  | Playing Settings Play.Start

-- | 今の画面の上に重ねるもの。
data Overlay
  = EditRules
  -- | 閉じたら、そのまま始めるか
  | HowTo Boolean
  -- | 記録を消した直後か
  | EditPrefs Boolean
  | AskClear
  | AskDiscard

type State =
  { loaded :: Loaded
  , prefs :: Prefs
  , settings :: Settings
  , records :: Records
  , saved :: Maybe Saved
  , screen :: Screen
  , overlay :: Maybe Overlay
  -- まだ曲を流し始めていない
  , silent :: Boolean
  }

data Action
  = Initialize
  | Start
  | Discard
  | Resume Saved
  | Open Overlay
  | Close
  | Choose Settings
  | SetSound Boolean
  | SetBackground String
  | SetMusic (Maybe String)
  | SetSoundStep Int
  | TryEffect
  | SetMusicStep Int
  | SetDesign String
  | Ignore
  | FirstTouch
  | ClearRecords
  | FromPlay Play.Output

type Slots = (play :: forall query. H.Slot query Play.Output Unit)

component :: forall query output m. MonadAff m => H.Component query Loaded output m
component = H.mkComponent
  { initialState: \loaded ->
      { loaded
      , prefs:
          { settings: Nothing
          , sound: true
          , soundStep: Nothing
          , music: Nothing
          , musicStep: Nothing
          , seenHowTo: []
          , background: Nothing
          , design: Nothing
          }
      , settings: loaded.config.rules.defaults
      , records: Object.empty
      , saved: Nothing
      , screen: Title
      , overlay: Nothing
      , silent: true
      }
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction, initialize = Just Initialize }
  }

render :: forall m. MonadAff m => State -> H.ComponentHTML Action Slots m
render { loaded, prefs, settings, records, saved, screen, overlay } =
  HH.div [ HP.id "app", HE.onClick (const FirstTouch), HP.style (joinWith ";" ([ maybe "" _.css background, "--tile-face:var(--design-" <> show design <> ")" ] <> faces)), HP.classes (if mixed then [ H.ClassName "mixed" ] else []) ] [ HH.div [ HP.id "backdrop" ] [], base, maybeOverlay ]
  where
  { rules, text } = loaded.config
  { choices } = rules

  background = case Array.find (\option -> Just option.id == prefs.background) loaded.backgrounds of
    Just chosen -> Just chosen
    Nothing -> Array.head loaded.backgrounds

  mixed = prefs.design == Just designMixed
  design = fromMaybe 0 (Array.findIndex (\option -> Just option.id == prefs.design) loaded.designs)
  faces = Array.mapWithIndex (\index { face } -> "--design-" <> show index <> ":" <> face) loaded.designs

  base = case screen of
    Title -> title
    Playing chosen start ->
      HH.slot (Proxy :: Proxy "play") unit Play.component
        { setup: { rules, settings: chosen, tiles: loaded.config.tiles, dictionary: loaded.dictionary, easy: loaded.easy }
        , text
        , ui: loaded.config.ui
        , start
        , effects: loaded.config.sound.effects
        , volume: effectVolume loaded.config.sound prefs
        , designs: Array.length loaded.designs
        , best: Records.best rules chosen records
        }
        FromPlay

  title =
    HH.main_
      [ HH.h1 [ HP.attr (HH.AttrName "aria-label") text.title ]
          (map (\letter -> HH.span [ HP.attr (HH.AttrName "aria-hidden") "true" ] [ HH.text (singleton letter) ]) (toCharArray text.title))
      , HH.p [ HP.id "summary" ] [ HH.text (summary text rules settings) ]
      , case saved of
          Just game -> button "resume" (Resume game) text.resume
          Nothing -> HH.text ""
      , button "start" Start text.start
      , button "open-rules" (Open EditRules) text.openRules
      , HH.footer_
          [ button "open-how-to" (Open (HowTo false)) text.howTo
          , button "open-prefs" (Open (EditPrefs false)) text.prefs
          ]
      , HH.section [ HP.id "records" ]
          [ HH.h2_ [ HH.text text.records ]
          , case Records.for rules settings records of
              [] -> HH.p_ [ HH.text text.noRecords ]
              entries -> HH.ol_ (map (\entry -> HH.li_ [ HH.text (entryText text entry) ]) entries)
          ]
      ]

  button :: forall slots. String -> Action -> String -> HH.HTML slots Action
  button id action label = HH.button [ HP.id id, HE.onClick (const action) ] [ HH.text label ]

  maybeOverlay = case overlay of
    Nothing -> HH.text ""
    Just EditRules -> dialog false rulesPanel
    Just (HowTo _) -> dialog true (howTo text rules playing <> [ closing ])
    Just (EditPrefs cleared) -> dialog true
      [ HH.h2_ [ HH.text text.prefs ]
      , choice
          { name: "sound"
          , label: text.sound
          , options: [ true, false ]
          , describe: if _ then text.soundOn else text.soundOff
          , enabled: const true
          , note: ""
          , current: prefs.sound
          , choose: SetSound
          }
      , level
          { name: "sound-volume"
          , label: text.soundVolume
          , top: loaded.config.sound.volumeSteps
          , current: soundStep loaded.config.sound prefs
          , choose: SetSoundStep
          , done: TryEffect
          }
      , choice
          { name: "music"
          , label: text.music
          , options: [ Just musicOff, Nothing ] <> map (Just <<< _.id) loaded.config.sound.tunes
          , describe: case _ of
              Nothing -> text.musicAll
              Just id
                | id == musicOff -> text.musicOff
                | otherwise -> maybe id _.name (Array.find (\tune -> tune.id == id) loaded.config.sound.tunes)
          , enabled: const true
          , note: ""
          , current: prefs.music
          , choose: SetMusic
          }
      , level
          { name: "music-volume"
          , label: text.musicVolume
          , top: loaded.config.sound.volumeSteps
          , current: musicStep loaded.config.sound prefs
          , choose: SetMusicStep
          , done: Ignore
          }
      , HH.fieldset [ HP.id "design" ]
          ( [ HH.legend_ [ HH.text text.design ] ] <> Array.mapWithIndex (\index { id, name } -> faceOption id name index) loaded.designs
              <> [ faceOption designMixed text.designMixed 0 ]
          )
      , HH.fieldset [ HP.id "background" ]
          ([ HH.legend_ [ HH.text text.background ] ] <> map swatch loaded.backgrounds)
      , button "clear-records" (Open AskClear) text.clearRecords
      , HH.p [ HP.attr (HH.AttrName "role") "status" ] [ HH.text (if cleared then text.cleared else "") ]
      , closing
      ]
    Just AskClear -> dialog true (question text.confirmClear ClearRecords (Open (EditPrefs false)))
    Just AskDiscard -> dialog false (question text.confirmDiscard Discard Close)

  -- 名前だけでは選びにくいので、絵柄を見せる
  swatch { id, name, css } = HH.label_
    [ HH.input
        [ HP.type_ HP.InputRadio
        , HP.name "background"
        , HP.checked ((_.id <$> background) == Just id)
        , HE.onChange (const (SetBackground id))
        ]
    , HH.span [ HP.class_ (H.ClassName "swatch"), HP.style css ] [ HH.b_ [ HH.text name ] ]
    ]

  faceOption id name index = HH.label_
    [ HH.input
        [ HP.type_ HP.InputRadio
        , HP.name "design"
        , HP.checked (if mixed then id == designMixed else id /= designMixed && index == design)
        , HE.onChange (const (SetDesign id))
        ]
    , if id == designMixed then HH.span [ HP.class_ (H.ClassName "face various") ]
        (Array.mapWithIndex (\at _ -> HH.i [ HP.style ("--tile-face:var(--design-" <> show at <> ")") ] []) (Array.take 4 loaded.designs))
      else HH.span [ HP.class_ (H.ClassName "face"), HP.style ("--tile-face:var(--design-" <> show index <> ")") ] []
    , HH.b_ [ HH.text name ]
    ]

  closing = HH.footer_ [ button "close" Close text.close ]

  question words yes no =
    [ HH.p_ [ HH.text words ], HH.footer_ [ button "yes" yes text.yes, button "no" no text.no ] ]

  -- 途中のプレイは、始めたときの設定のまま続く
  playing = case screen of
    Playing chosen _ -> chosen
    Title -> settings

  rulesPanel =
    [ HH.h2_ [ HH.text text.rulesHeading ]
    , rule "control" text.control choices.control (controlText text) settings.control settings { control = _ }
    , rule "time-limit" text.timeLimit choices.timeLimitSeconds (timeLimitText text) settings.timeLimitSeconds
        (withinLimit <<< settings { timeLimitSeconds = _ })
    , choice
        { name: "refill"
        , label: text.refill
        , options: choices.refill
        , describe: refillText text
        , enabled: allowed settings
        , note: joinWith " " $
            (if Array.all (allowed settings) choices.refill then [] else [ text.refillNeedsTime ])
              <> if settings.control == Place then [ text.refillNoneForPlace ] else []
        , current: settings.refill
        , choose: Choose <<< settings { refill = _ }
        }
    , rule "board" text.board choices.board (boardText text) settings.board settings { board = _ }
    , rule "shape" text.shape choices.shape (shapeText text rules) settings.shape settings { shape = _ }
    , case settings.control of
        Trace -> rule "min-word-length" text.minWordLength choices.minWordLength (minWordLengthText text) settings.minWordLength
          settings { minWordLength = _ }
        _ -> HH.fieldset_
          [ HH.legend_ [ HH.text text.minWordLength ]
          , HH.p_ [ HH.text (fill text.minWordLengthFixed [ Tuple "count" (show (minWordLength rules settings)) ]) ]
          ]
    , rule "hints" text.hints choices.hints (hintsText text) settings.hints settings { hints = _ }
    , HH.footer_ [ button "reset-rules" (Choose rules.defaults) text.resetRules, button "close-rules" Close text.closeRules ]
    ]

  rule :: forall a slots. Eq a => String -> String -> Array a -> (a -> String) -> a -> (a -> Settings) -> HH.HTML slots Action
  rule name label options describe current set =
    choice { name, label, options, describe, enabled: const true, note: "", current, choose: Choose <<< set }

  -- 無制限のまま制限時間をなくしたら、補充を選べる値に戻す
  withinLimit changed
    | allowed changed changed.refill = changed
    | allowed changed rules.defaults.refill = changed { refill = rules.defaults.refill }
    | otherwise = changed { refill = fromMaybe changed.refill (Array.find (allowed changed) choices.refill) }

handleAction :: forall output m. MonadAff m => Action -> H.HalogenM State Action Slots output m Unit
handleAction = case _ of
  Initialize -> do
    H.liftEffect followVisibility
    rules <- H.gets _.loaded.config.rules
    prefs <- H.liftEffect (Storage.load Storage.prefs)
    records <- H.liftEffect (Storage.load Storage.records)
    saved <- H.liftEffect (Storage.load Storage.game)
    for_ prefs \stored -> H.modify_ _
      { prefs = stored
      , settings = fromMaybe rules.defaults (Array.find (offers rules) (Array.fromFoldable stored.settings))
      }
    for_ records \stored -> H.modify_ _ { records = stored }
    H.modify_ _ { saved = Array.find (resumable rules) (Array.fromFoldable saved) }

  Start -> do
    saved <- H.gets _.saved
    if isJust saved then handleAction (Open AskDiscard) else begin

  Discard -> do
    forget
    H.modify_ _ { overlay = Nothing }
    begin

  Resume saved -> H.modify_ _ { screen = Playing saved.settings (Play.Resume saved.state) }

  Open overlay -> H.modify_ _ { overlay = Just overlay }

  Close -> do
    { overlay, settings } <- H.get
    H.modify_ _ { overlay = Nothing }
    case overlay of
      Just (HowTo true) -> do
        changePrefs \prefs -> prefs { seenHowTo = Array.snoc prefs.seenHowTo settings.control }
        begin
      _ -> pure unit

  Choose settings -> do
    H.modify_ _ { settings = settings }
    changePrefs _ { settings = Just settings }

  SetSound sound -> changePrefs _ { sound = sound }

  -- ブラウザは、最初に触れられるまで音を出せない
  FirstTouch -> do
    waiting <- H.gets _.silent
    when waiting do
      H.modify_ _ { silent = false }
      music

  SetMusic id -> do
    changePrefs _ { music = id }
    H.modify_ _ { silent = false }
    music

  SetSoundStep step -> changePrefs _ { soundStep = Just step }

  -- 新しい音量を耳で確かめられるようにする
  TryEffect -> do
    { prefs, loaded: { config: { sound } } } <- H.get
    let volume = effectVolume sound prefs
    when (volume > 0.0) (H.liftEffect (playEffect volume sound.effects.made))

  SetMusicStep step -> do
    changePrefs _ { musicStep = Just step }
    { prefs, loaded: { config: { sound } } } <- H.get
    H.liftEffect (setMusicVolume (musicVolume sound prefs))

  Ignore -> pure unit

  SetDesign id -> changePrefs _ { design = Just id }

  SetBackground id -> changePrefs _ { background = Just id }

  ClearRecords -> do
    H.liftEffect (Storage.remove Storage.records)
    H.modify_ _ { records = Object.empty, overlay = Just (EditPrefs true) }

  FromPlay output -> case output of
    Play.Progress state -> whilePlaying \settings -> do
      let saved = { settings, state }
      H.modify_ _ { saved = Just saved }
      H.liftEffect (Storage.save Storage.game saved)
    Play.Ended state -> whilePlaying \settings -> do
      forget
      when (state.score > 0) do
        { records, loaded: { config: { rules } } } <- H.get
        date <- today
        let added = Records.insert rules settings (Records.entryOf date state) records
        H.modify_ _ { records = added }
        H.liftEffect (Storage.save Storage.records added)
    Play.OpenHowTo -> handleAction (Open (HowTo false))
    Play.OpenPrefs -> handleAction (Open (EditPrefs false))
    Play.ToTitle -> H.modify_ _ { screen = Title }
  where
  music = do
    { prefs, loaded: { config: { sound } } } <- H.get
    H.liftEffect $ playMusic (musicVolume sound prefs) case prefs.music of
      Nothing -> sound.tunes
      Just id -> Array.filter (\tune -> tune.id == id) sound.tunes

  -- 補充なしで配られた駒を置いていた頃の続きは、今のルールでは続けられない
  resumable rules { settings, state } =
    offers rules settings && not (freeLetters settings && not (Array.null state.hand))

  -- その操作で初めて遊ぶときは、先に遊び方を見せる
  begin = do
    { prefs, settings } <- H.get
    if Array.elem settings.control prefs.seenHowTo then do
      seed <- H.liftEffect (randomInt 0 2147483647)
      H.modify_ _ { screen = Playing settings (Play.New seed) }
    else H.modify_ _ { overlay = Just (HowTo true) }

  forget = do
    H.liftEffect (Storage.remove Storage.game)
    H.modify_ _ { saved = Nothing }

  changePrefs change = do
    prefs <- H.gets (change <<< _.prefs)
    H.modify_ _ { prefs = prefs }
    H.liftEffect (Storage.save Storage.prefs prefs)

  whilePlaying run = H.gets _.screen >>= case _ of
    Playing settings _ -> run settings
    Title -> pure unit

-- | 曲の id の代わりに保存する、音楽を流さないという印。
musicOff :: String
musicOff = "off"

-- | 柄の id の代わりに保存する、駒ごとに違う柄にするという印。
designMixed :: String
designMixed = "mixed"

soundStep :: Sound -> Prefs -> Int
soundStep sound prefs = clamp 0 sound.volumeSteps (fromMaybe sound.effectStep prefs.soundStep)

musicStep :: Sound -> Prefs -> Int
musicStep sound prefs = clamp 0 sound.volumeSteps (fromMaybe sound.musicStep prefs.musicStep)

-- | 効果音の大きさ。切なら0。
effectVolume :: Sound -> Prefs -> Number
effectVolume sound prefs
  | prefs.sound = sound.effectVolume * Int.toNumber (soundStep sound prefs) / Int.toNumber sound.volumeSteps
  | otherwise = 0.0

musicVolume :: Sound -> Prefs -> Number
musicVolume sound prefs = sound.musicVolume * Int.toNumber (musicStep sound prefs) / Int.toNumber sound.volumeSteps

-- | 端末の時計での今日の日付。
today :: forall m. MonadEffect m => m String
today = H.liftEffect do
  date <- JSDate.now
  year <- JSDate.getFullYear date
  month <- JSDate.getMonth date
  day <- JSDate.getDate date
  pure (joinWith "/" (map (show <<< Int.round) [ year, month + 1.0, day ]))
