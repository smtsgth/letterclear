-- | 設定ファイルの型と検査。ファイルは読まず、受け取った文字列だけを調べる。
module Core.Config
  ( Amount(..)
  , Background
  , BoardShape
  , BoardSize
  , Choices
  , Config
  , ConfigError(..)
  , Control(..)
  , DictionaryInfo
  , KeyPage
  , Location
  , Modes
  , Pos
  , Problem(..)
  , Rules
  , Score
  , Settings
  , Shape
  , Sounds
  , Sources
  , Text
  , TileWeight
  , Tiles
  , Ui
  , allowed
  , boardShape
  , configPaths
  , describeError
  , freeLetters
  , minWordLength
  , offers
  , parseBackgrounds
  , parseConfig
  , parseDictionaryInfo
  , parseRules
  , parseText
  , parseTiles
  , parseUi
  ) where

import Prelude

import Data.Argonaut.Core (Json, toArray, toBoolean, toNumber, toObject, toString)
import Data.Argonaut.Core as Json
import Data.Argonaut.Decode (class DecodeJson, JsonDecodeError(..), decodeJson)
import Data.Argonaut.Encode (class EncodeJson, encodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (sum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Ord (abs)
import Data.String (Pattern(..), split)
import Data.String.CodePoints as String
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Traversable (traverse)
import Data.TraversableWithIndex (traverseWithIndex)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object
import Prim.Row (class Cons, class Lacks) as Row
import Prim.RowList (class RowToList, Cons, Nil, RowList)
import Record as Record
import Type.Proxy (Proxy(..))

data Amount = Limited Int | Unlimited

derive instance Eq Amount

instance EncodeJson Amount where
  encodeJson = case _ of
    Limited count -> encodeJson count
    Unlimited -> encodeJson "unlimited"

instance DecodeJson Amount where
  decodeJson json
    | toString json == Just "unlimited" = Right Unlimited
    | otherwise = Limited <$> decodeJson json

instance Show Amount where
  show (Limited n) = "(Limited " <> show n <> ")"
  show Unlimited = "Unlimited"

-- | 遊び方の操作。増やすと、対応が要る場所をコンパイラーが教える。
data Control = Trace | Swap | Place

derive instance Eq Control

instance EncodeJson Control where
  encodeJson = encodeJson <<< case _ of
    Trace -> "trace"
    Swap -> "swap"
    Place -> "place"

instance DecodeJson Control where
  decodeJson json = decodeJson json >>= case _ of
    "trace" -> Right Trace
    "swap" -> Right Swap
    "place" -> Right Place
    _ -> Left (UnexpectedValue json)

instance Show Control where
  show = case _ of
    Trace -> "Trace"
    Swap -> "Swap"
    Place -> "Place"

type BoardSize = { columns :: Int, rows :: Int }

-- | 列は左から、段は下から、どちらも 0 から数える。
type Pos = { column :: Int, row :: Int }

-- | 長方形から missing のマスを除いた形。
type BoardShape = { size :: BoardSize, missing :: Array Pos }

-- | 選べる形。同じ名前で、盤面の大きさごとに描く。
type Shape = { id :: String, name :: String, drawings :: Array BoardShape }

-- | 遊ぶ人が選べるルール。1回のプレイの間は変わらない。
type Settings =
  { control :: Control
  , timeLimitSeconds :: Maybe Int
  , refill :: Amount
  , board :: BoardSize
  -- | Shape の id。Nothing は長方形
  , shape :: Maybe String
  , minWordLength :: Int
  , hints :: Amount
  }

type Choices =
  { control :: Array Control
  , timeLimitSeconds :: Array (Maybe Int)
  , refill :: Array Amount
  , board :: Array BoardSize
  , shape :: Array (Maybe String)
  , minWordLength :: Array Int
  , hints :: Array Amount
  }

-- | 操作ごとの決まり。なぞる操作の最短は、遊ぶ人が選ぶので、ここにはない。
type Modes =
  { swap :: { minWordLength :: Int }
  , place :: { minWordLength :: Int, handSize :: Int, filledRatio :: Number, lettersPerGap :: Number }
  }

type Score = { exponent :: Int, coefficient :: Int }

type Rules =
  { defaults :: Settings
  , choices :: Choices
  , shapes :: Array Shape
  , modes :: Modes
  , maxWordLength :: Int
  , score :: Score
  , allowRepeatedWords :: Boolean
  , recordCount :: Int
  }

type TileWeight = { letter :: String, weight :: Int }

-- | 好きな文字を選ぶ一覧の1枚。段ごとに文字を並べ、「・」は何も置かない。
type KeyPage = { label :: String, rows :: Array String }

type Tiles =
  { script :: String
  , tiles :: Array TileWeight
  , enlarge :: Object String
  , keyboard :: Array KeyPage
  }

-- | 高さ(Hz)の列。順に鳴らす。
type Sounds = { noteMs :: Int, made :: Array Number, rejected :: Array Number, over :: Array Number }

type Ui =
  { moveMs :: Int
  , vanishMs :: Int
  , fallMs :: Int
  , shakeMs :: Int
  , tickMs :: Int
  , minTilePx :: Int
  , maxTilePx :: Int
  , hitRadius :: Number
  , volume :: Number
  , sounds :: Sounds
  }

type Text =
  { title :: String
  , score :: String
  , wordCount :: String
  , refillLeft :: String
  , refillUnlimited :: String
  , restart :: String
  , quit :: String
  , hintTrace :: String
  , hintSwap :: String
  , hintPlace :: String
  , made :: String
  , notInDictionary :: String
  , alreadyUsed :: String
  , tooShort :: String
  , tooLong :: String
  , invalidPath :: String
  , noWord :: String
  , notNeighbours :: String
  , occupied :: String
  , wordsLeft :: String
  , swapsLeft :: String
  , start :: String
  , openRules :: String
  , closeRules :: String
  , resetRules :: String
  , rulesHeading :: String
  , control :: String
  , controlTrace :: String
  , controlSwap :: String
  , controlPlace :: String
  , refill :: String
  , refillUnlimitedChoice :: String
  , refillNone :: String
  , refillCount :: String
  , board :: String
  , boardSize :: String
  , shape :: String
  , shapeRectangle :: String
  , minWordLength :: String
  , minWordLengthCount :: String
  , minWordLengthFixed :: String
  , confirmRestart :: String
  , confirmQuit :: String
  , yes :: String
  , no :: String
  , overHeading :: String
  , quitHeading :: String
  , resultWords :: String
  , resultNoWords :: String
  , again :: String
  , toTitle :: String
  , resume :: String
  , hint :: String
  , hintUnlimited :: String
  , hintFound :: String
  , hintSwapFound :: String
  , hintPlaceFound :: String
  , hintNone :: String
  , pause :: String
  , menuHeading :: String
  , backToPlay :: String
  , best :: String
  , newBest :: String
  , timeLeft :: String
  , timeUpHeading :: String
  , records :: String
  , noRecords :: String
  , recordLine :: String
  , timeLimit :: String
  , timeLimitNone :: String
  , timeLimitMinutes :: String
  , timeLimitSeconds :: String
  , hints :: String
  , hintsNone :: String
  , hintsCount :: String
  , hintsUnlimited :: String
  , refillNeedsTime :: String
  , usedRules :: String
  , howTo :: String
  , howToTrace :: String
  , howToSwap :: String
  , howToPlace :: String
  , howToFall :: String
  , howToHand :: String
  , howToSmall :: String
  , howToEnd :: String
  , close :: String
  , prefs :: String
  , sound :: String
  , soundOn :: String
  , soundOff :: String
  , clearRecords :: String
  , confirmClear :: String
  , cleared :: String
  , background :: String
  , howToWrite :: String
  , howToEndWrite :: String
  , hintWrite :: String
  , hintWriteFound :: String
  , placesLeft :: String
  , refillNoneForPlace :: String
  , figureTraceBefore :: String
  , figureTraceAfter :: String
  , figureSwapBefore :: String
  , figureSwapAfter :: String
  , figurePlaceBefore :: String
  , figurePlaceAfter :: String
  , figureFallBefore :: String
  , figureFallAfter :: String
  , confirmDiscard :: String
  , howToEndPlace :: String
  }

-- | 画面の背景。絵柄は color の上に敷き詰める。
type Background =
  { id :: String
  , name :: String
  , color :: String
  -- | 文字や結果をのせる板の色
  , panel :: String
  , image :: Maybe String
  }

type DictionaryInfo =
  { wordList :: String
  , easyWordList :: String
  , name :: String
  , version :: String
  , notice :: String
  }

type Config =
  { rules :: Rules
  , tiles :: Tiles
  , ui :: Ui
  , text :: Text
  , dictionary :: DictionaryInfo
  , backgrounds :: Array Background
  }

-- | 設定ファイルごとの値。場所にも、読み込んだ中身にも使う。
type Sources =
  { rules :: String
  , tiles :: String
  , ui :: String
  , text :: String
  , dictionary :: String
  , backgrounds :: String
  }

type Location = { file :: String, field :: String }

data Problem
  = InvalidJson String
  | Absent
  | WrongType String
  | OutOfRange String

derive instance Eq Problem

data ConfigError = ConfigError Location Problem

derive instance Eq ConfigError

instance Show ConfigError where
  show = describeError

configPaths :: Sources
configPaths =
  { rules: "config/rules.json"
  , tiles: "config/tiles.json"
  , ui: "config/ui.json"
  , text: "config/text.json"
  , dictionary: "config/dictionary.json"
  , backgrounds: "config/backgrounds.json"
  }

describeError :: ConfigError -> String
describeError (ConfigError { file, field } problem) =
  file <> (if field == "" then "" else " の " <> field) <> ": " <> case problem of
    InvalidJson message -> "JSON として読めません(" <> message <> ")"
    Absent -> "項目がありません"
    WrongType expected -> expected <> "を書いてください"
    OutOfRange rule -> rule

-- | すべてのファイルを調べ、誤りはファイルごとに最初の1件を集めて返す。
parseConfig :: Sources -> Either (Array ConfigError) Config
parseConfig sources =
  case rules, tiles, ui, text, dictionary, backgrounds of
    Right r, Right t, Right u, Right x, Right d, Right b ->
      Right { rules: r, tiles: t, ui: u, text: x, dictionary: d, backgrounds: b }
    _, _, _, _, _, _ ->
      Left (errors rules <> errors tiles <> errors ui <> errors text <> errors dictionary <> errors backgrounds)
  where
  rules = parseRules sources.rules
  tiles = parseTiles sources.tiles
  ui = parseUi sources.ui
  text = parseText sources.text
  dictionary = parseDictionaryInfo sources.dictionary
  backgrounds = parseBackgrounds sources.backgrounds

  errors :: forall a. Either ConfigError a -> Array ConfigError
  errors = either Array.singleton (const [])

parseRules :: String -> Either ConfigError Rules
parseRules = parseFile configPaths.rules \at json -> do
  maxWordLength <- key "maxWordLength" (atLeast 1) at json
  defaults <- key "defaults" (settings maxWordLength) at json
  choices <- key "choices" (choicesOf maxWordLength) at json
  shapes <- key "shapes" (array shapeOf) at json
  modes <- key "modes" (modesOf maxWordLength) at json
  score <- key "score" scoreOf at json
  allowRepeatedWords <- key "allowRepeatedWords" boolean at json
  recordCount <- key "recordCount" (atLeast 1) at json
  let
    offered :: forall a. Eq a => String -> a -> Array a -> Either ConfigError Unit
    offered name value options =
      check (Array.elem value options) (child (child at "defaults") name)
        "choices にある値から選んでください"
  offered "control" defaults.control choices.control
  offered "timeLimitSeconds" defaults.timeLimitSeconds choices.timeLimitSeconds
  offered "refill" defaults.refill choices.refill
  offered "board" defaults.board choices.board
  offered "shape" defaults.shape choices.shape
  check (Array.all (\id -> Array.any (\shape -> shape.id == id) shapes) (Array.catMaybes choices.shape))
    (child (child at "choices") "shape")
    "shapes にある id から選んでください"
  check (Array.all (\{ drawings } -> Array.sort (map _.size drawings) == Array.sort choices.board) shapes)
    (child at "shapes")
    "drawings には、choices.board の大きさごとに1つずつ描いてください"
  offered "minWordLength" defaults.minWordLength choices.minWordLength
  offered "hints" defaults.hints choices.hints
  check (allowed defaults defaults.refill)
    (child (child at "defaults") "refill")
    "無制限にできるのは、timeLimitSeconds があるときだけです"
  pure { defaults, choices, shapes, modes, maxWordLength, score, allowRepeatedWords, recordCount }
  where
  settings maxWordLength at json = do
    control <- key "control" controlOf at json
    timeLimitSeconds <- key "timeLimitSeconds" (nullable (atLeast 1)) at json
    refill <- key "refill" amount at json
    board <- key "board" boardSize at json
    shape <- key "shape" (nullable string) at json
    shortest <- key "minWordLength" (within 1 maxWordLength) at json
    hints <- key "hints" amount at json
    pure { control, timeLimitSeconds, refill, board, shape, minWordLength: shortest, hints }

  choicesOf maxWordLength at json = do
    control <- key "control" (array controlOf) at json
    timeLimitSeconds <- key "timeLimitSeconds" (array (nullable (atLeast 1))) at json
    refill <- key "refill" (array amount) at json
    board <- key "board" (array boardSize) at json
    shape <- key "shape" (array (nullable string)) at json
    shortest <- key "minWordLength" (array (within 1 maxWordLength)) at json
    hints <- key "hints" (array amount) at json
    pure { control, timeLimitSeconds, refill, board, shape, minWordLength: shortest, hints }

  controlOf at json = string at json >>= case _ of
    "trace" -> Right Trace
    "swap" -> Right Swap
    "place" -> Right Place
    _ -> Left (ConfigError at (OutOfRange "\"trace\"、\"swap\"、\"place\" のどれかにしてください"))

  modesOf maxWordLength at json = do
    let minimumLength = key "minWordLength" (within 1 maxWordLength)
    swap <- key "swap" (\a j -> { minWordLength: _ } <$> minimumLength a j) at json
    place <- key "place" (placeOf minimumLength) at json
    pure { swap, place }

  placeOf minimumLength at json = do
    minLength <- minimumLength at json
    handSize <- key "handSize" (within 1 10) at json
    filledRatio <- key "filledRatio" number at json
    check (filledRatio >= 0.0 && filledRatio < 1.0) (child at "filledRatio") "0以上1未満にしてください"
    lettersPerGap <- key "lettersPerGap" number at json
    check (lettersPerGap > 0.0) (child at "lettersPerGap") "0より大きくしてください"
    pure { minWordLength: minLength, handSize, filledRatio, lettersPerGap }

  scoreOf at json = do
    exponent <- key "exponent" (within 0 5) at json
    coefficient <- key "coefficient" (atLeast 1) at json
    pure { exponent, coefficient }

  shapeOf at json = do
    id <- key "id" string at json
    name <- key "name" string at json
    drawings <- key "drawings" (array drawing) at json
    pure { id, name, drawings }

  -- 上の段から「/」で区切り、駒の入るマスを「#」、欠けたマスを「.」で書く
  drawing at json = do
    lines <- map String.toCodePointArray <<< split (Pattern "/") <$> string at json
    let
      size = { columns: maybe 0 Array.length (Array.head lines), rows: Array.length lines }
      marked mark = do
        Tuple row line <- Array.mapWithIndex Tuple (Array.reverse lines)
        Tuple column letter <- Array.mapWithIndex Tuple line
        if String.singleton letter == mark then [ { column, row } ] else []
      cells = marked "#"
      missing = marked "."
    check (Array.all (\line -> Array.length line == size.columns) lines) at "どの段も同じ長さにしてください"
    check (Array.length cells + Array.length missing == size.columns * size.rows) at "マスは「#」か「.」で書いてください"
    check (connected cells) at "「#」は、縦か横ですべてつながるようにしてください"
    pure { size, missing }

  boardSize at json = do
    columns <- key "columns" (within 1 20) at json
    rows <- key "rows" (within 1 20) at json
    pure { columns, rows }

parseTiles :: String -> Either ConfigError Tiles
parseTiles = parseFile configPaths.tiles \at json -> do
  script <- key "script" string at json
  tiles <- key "tiles" (array tile) at json
  enlarge <- key "enlarge" letterMap at json
  keyboard <- key "keyboard" (array keyPage) at json
  let
    letters = map _.letter tiles
    keys = Array.filter (_ /= "・") (keyboard >>= _.rows >>= String.toCodePointArray >>> map String.singleton)
  check (Array.length (Array.nub letters) == Array.length letters) (child at "tiles")
    "同じ文字が2回以上あります"
  check (sum (map _.weight tiles) > 0) (child at "tiles")
    "weight が1以上の文字を、少なくとも1つ書いてください"
  check (Array.sort keys == Array.sort letters) (child at "keyboard")
    "tiles の文字を、1回ずつすべて並べてください"
  pure { script, tiles, enlarge, keyboard }
  where
  keyPage at json = do
    label <- key "label" string at json
    rows <- key "rows" (array string) at json
    pure { label, rows }

  tile at json = do
    letter <- key "letter" oneLetter at json
    weight <- key "weight" (within 0 1000000) at json
    pure { letter, weight }

  letterMap at json = do
    entries <- object at json
    void $ traverse (\from -> oneLetter (child at from) (Json.fromString from)) (Object.keys entries)
    traverseWithIndex (\from -> oneLetter (child at from)) entries

parseUi :: String -> Either ConfigError Ui
parseUi = parseFile configPaths.ui \at json -> do
  moveMs <- key "moveMs" (atLeast 0) at json
  vanishMs <- key "vanishMs" (atLeast 0) at json
  fallMs <- key "fallMs" (atLeast 0) at json
  shakeMs <- key "shakeMs" (atLeast 0) at json
  tickMs <- key "tickMs" (atLeast 1) at json
  minTilePx <- key "minTilePx" (atLeast 1) at json
  maxTilePx <- key "maxTilePx" (atLeast minTilePx) at json
  hitRadius <- key "hitRadius" number at json
  check (hitRadius > 0.0 && hitRadius <= 0.5) (child at "hitRadius") "0より大きく0.5以下にしてください"
  volume <- key "volume" number at json
  check (volume >= 0.0 && volume <= 1.0) (child at "volume") "0以上1以下にしてください"
  sounds <- key "sounds" soundsOf at json
  pure { moveMs, vanishMs, fallMs, shakeMs, tickMs, minTilePx, maxTilePx, hitRadius, volume, sounds }
  where
  soundsOf at json = do
    noteMs <- key "noteMs" (atLeast 1) at json
    made <- key "made" (array number) at json
    rejected <- key "rejected" (array number) at json
    over <- key "over" (array number) at json
    pure { noteMs, made, rejected, over }

parseText :: String -> Either ConfigError Text
parseText = parseFile configPaths.text strings

parseBackgrounds :: String -> Either ConfigError (Array Background)
parseBackgrounds = parseFile configPaths.backgrounds \at json -> do
  backgrounds <- array background at json
  let ids = map _.id backgrounds
  check (Array.length (Array.nub ids) == Array.length ids) at "同じ id が2回以上あります"
  pure backgrounds
  where
  background at json = do
    id <- key "id" string at json
    name <- key "name" string at json
    color <- key "color" string at json
    panel <- key "panel" string at json
    image <- key "image" (nullable string) at json
    pure { id, name, color, panel, image }

parseDictionaryInfo :: String -> Either ConfigError DictionaryInfo
parseDictionaryInfo = parseFile configPaths.dictionary \at json -> do
  wordList <- key "wordList" string at json
  easyWordList <- key "easyWordList" string at json
  name <- key "name" string at json
  version <- key "version" string at json
  notice <- key "notice" string at json
  pure { wordList, easyWordList, name, version, notice }

-- | 制限時間がないと終わらないので、補充の無制限は選べない。
allowed :: Settings -> Amount -> Boolean
allowed settings refill = refill /= Unlimited || settings.timeLimitSeconds /= Nothing

-- | 選んだ大きさと形の盤面。
boardShape :: Rules -> Settings -> BoardShape
boardShape rules { board, shape } = fromMaybe { size: board, missing: [] } do
  id <- shape
  { drawings } <- Array.find (\option -> option.id == id) rules.shapes
  Array.find (\drawing -> drawing.size == board) drawings

-- | 手持ちを使わず、好きな文字を選んで置く遊び方か。
freeLetters :: Settings -> Boolean
freeLetters settings = settings.control == Place && settings.refill == Limited 0

-- | 保存してあった設定が、今の選択肢にすべてあるか。
offers :: Rules -> Settings -> Boolean
offers { choices } settings =
  Array.elem settings.control choices.control
    && Array.elem settings.timeLimitSeconds choices.timeLimitSeconds
    && Array.elem settings.refill choices.refill
    && Array.elem settings.board choices.board
    && Array.elem settings.shape choices.shape
    && Array.elem settings.minWordLength choices.minWordLength
    && Array.elem settings.hints choices.hints
    && allowed settings settings.refill

-- | その設定で単語とみなす、最短の長さ。
minWordLength :: Rules -> Settings -> Int
minWordLength rules settings = case settings.control of
  Trace -> settings.minWordLength
  Swap -> rules.modes.swap.minWordLength
  Place -> rules.modes.place.minWordLength

-- | 縦か横にたどって、すべてのマスに行けるか。
connected :: Array Pos -> Boolean
connected cells = not (Array.null cells) && Array.length (spread (Array.take 1 cells)) == Array.length cells
  where
  spread reached =
    let
      next = Array.filter (\cell -> Array.elem cell reached || Array.any (beside cell) reached) cells
    in
      if Array.length next == Array.length reached then reached else spread next
  beside a b = abs (a.column - b.column) + abs (a.row - b.row) == 1

-- 以下は、項目の場所を覚えながら読むための小さな部品

type Decoder a = Location -> Json -> Either ConfigError a

parseFile :: forall a. String -> Decoder a -> String -> Either ConfigError a
parseFile file decoder source = case jsonParser source of
  Left message -> Left (ConfigError at (InvalidJson message))
  Right json -> decoder at json
  where
  at = { file, field: "" }

child :: Location -> String -> Location
child at name = at { field = if at.field == "" then name else at.field <> "." <> name }

check :: Boolean -> Location -> String -> Either ConfigError Unit
check ok at rule = if ok then Right unit else Left (ConfigError at (OutOfRange rule))

expect :: forall a. String -> (Json -> Maybe a) -> Decoder a
expect expected read at json = maybe (Left (ConfigError at (WrongType expected))) Right (read json)

object :: Decoder (Object Json)
object = expect "{ } で囲んだ項目" toObject

key :: forall a. String -> Decoder a -> Decoder a
key name decoder at json = do
  fields <- object at json
  case Object.lookup name fields of
    Nothing -> Left (ConfigError (child at name) Absent)
    Just value -> decoder (child at name) value

string :: Decoder String
string = expect "文字列" toString

boolean :: Decoder Boolean
boolean = expect "true か false " toBoolean

number :: Decoder Number
number = expect "数" toNumber

int :: Decoder Int
int = expect "整数" (toNumber >=> Int.fromNumber)

atLeast :: Int -> Decoder Int
atLeast low at json = do
  value <- int at json
  check (value >= low) at (show low <> "以上にしてください")
  pure value

within :: Int -> Int -> Decoder Int
within low high at json = do
  value <- int at json
  check (value >= low && value <= high) at (show low <> "以上" <> show high <> "以下にしてください")
  pure value

nullable :: forall a. Decoder a -> Decoder (Maybe a)
nullable decoder at json
  | Json.isNull json = Right Nothing
  | otherwise = Just <$> decoder at json

amount :: Decoder Amount
amount at json
  | toString json == Just "unlimited" = Right Unlimited
  | otherwise = case toNumber json of
      Nothing -> Left (ConfigError at (WrongType "整数か \"unlimited\" "))
      Just _ -> Limited <$> atLeast 0 at json

array :: forall a. Decoder a -> Decoder (Array a)
array decoder at json = do
  items <- expect "[ ] で囲んだ一覧" toArray at json
  check (not (Array.null items)) at "1つ以上書いてください"
  traverseWithIndex (\index -> decoder (child at (show (index + 1) <> "番目"))) items

oneLetter :: Decoder String
oneLetter at json = do
  value <- string at json
  check (String.length value == 1) at "1文字にしてください"
  pure value

-- | 文字列だけの項目を、型に書いた名前どおりに読む。
strings :: forall list row. RowToList row list => Strings list row => Decoder (Record row)
strings = stringsOf (Proxy :: Proxy list)

class Strings (list :: RowList Type) (row :: Row Type) | list -> row where
  stringsOf :: Proxy list -> Decoder (Record row)

instance Strings Nil () where
  stringsOf _ _ _ = Right {}

instance
  ( IsSymbol name
  , Strings rest others
  , Row.Cons name String others row
  , Row.Lacks name others
  ) =>
  Strings (Cons name String rest) row where
  stringsOf _ at json = do
    value <- key (reflectSymbol name) string at json
    others <- stringsOf (Proxy :: Proxy rest) at json
    pure (Record.insert name value others)
    where
    name = Proxy :: Proxy name
