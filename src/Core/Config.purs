-- | 設定ファイルの型と検査。ファイルは読まず、受け取った文字列だけを調べる。
module Core.Config
  ( Amount(..)
  , BoardSize
  , Choices
  , Config
  , ConfigError(..)
  , Control(..)
  , DictionaryInfo
  , Location
  , Problem(..)
  , Rules
  , Score
  , Settings
  , Sources
  , Text
  , TileWeight
  , Tiles
  , Ui
  , configPaths
  , describeError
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
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (sum)
import Data.Int as Int
import Data.Maybe (Maybe(..), maybe)
import Data.String.CodePoints as String
import Data.Traversable (traverse)
import Data.TraversableWithIndex (traverseWithIndex)
import Foreign.Object (Object)
import Foreign.Object as Object

data Amount = Limited Int | Unlimited

derive instance Eq Amount

instance Show Amount where
  show (Limited n) = "(Limited " <> show n <> ")"
  show Unlimited = "Unlimited"

-- | 遊び方の操作。増やすと、対応が要る場所をコンパイラーが教える。
data Control = Trace

derive instance Eq Control

instance Show Control where
  show Trace = "Trace"

type BoardSize = { columns :: Int, rows :: Int }

-- | 遊ぶ人が選べるルール。1回のプレイの間は変わらない。
type Settings =
  { control :: Control
  , timeLimitSeconds :: Maybe Int
  , refill :: Amount
  , board :: BoardSize
  , minWordLength :: Int
  , hints :: Amount
  }

type Choices =
  { control :: Array Control
  , timeLimitSeconds :: Array (Maybe Int)
  , refill :: Array Amount
  , board :: Array BoardSize
  , minWordLength :: Array Int
  , hints :: Array Amount
  }

type Score = { exponent :: Int, coefficient :: Int }

type Rules =
  { defaults :: Settings
  , choices :: Choices
  , maxWordLength :: Int
  , score :: Score
  , allowRepeatedWords :: Boolean
  }

type TileWeight = { letter :: String, weight :: Int }

type Tiles =
  { script :: String
  , tiles :: Array TileWeight
  , enlarge :: Object String
  }

type Ui =
  { vanishMs :: Int
  , fallMs :: Int
  , shakeMs :: Int
  , minTilePx :: Int
  , maxTilePx :: Int
  , hitRadius :: Number
  }

type Text =
  { title :: String
  , score :: String
  , wordCount :: String
  , refillLeft :: String
  , refillUnlimited :: String
  , restart :: String
  , guide :: String
  , made :: String
  , notInDictionary :: String
  , alreadyUsed :: String
  , tooShort :: String
  , tooLong :: String
  , invalidPath :: String
  }

type DictionaryInfo =
  { wordList :: String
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
  }

-- | 設定ファイルごとの値。場所にも、読み込んだ中身にも使う。
type Sources =
  { rules :: String
  , tiles :: String
  , ui :: String
  , text :: String
  , dictionary :: String
  }

type Location = { file :: String, field :: String }

data Problem
  = InvalidJson String
  | Missing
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
  }

describeError :: ConfigError -> String
describeError (ConfigError { file, field } problem) =
  file <> (if field == "" then "" else " の " <> field) <> ": " <> case problem of
    InvalidJson message -> "JSON として読めません(" <> message <> ")"
    Missing -> "項目がありません"
    WrongType expected -> expected <> "を書いてください"
    OutOfRange rule -> rule

-- | すべてのファイルを調べ、誤りはファイルごとに最初の1件を集めて返す。
parseConfig :: Sources -> Either (Array ConfigError) Config
parseConfig sources =
  case rules, tiles, ui, text, dictionary of
    Right r, Right t, Right u, Right x, Right d ->
      Right { rules: r, tiles: t, ui: u, text: x, dictionary: d }
    _, _, _, _, _ ->
      Left (errors rules <> errors tiles <> errors ui <> errors text <> errors dictionary)
  where
  rules = parseRules sources.rules
  tiles = parseTiles sources.tiles
  ui = parseUi sources.ui
  text = parseText sources.text
  dictionary = parseDictionaryInfo sources.dictionary

  errors :: forall a. Either ConfigError a -> Array ConfigError
  errors = either Array.singleton (const [])

parseRules :: String -> Either ConfigError Rules
parseRules = parseFile configPaths.rules \at json -> do
  maxWordLength <- key "maxWordLength" (atLeast 1) at json
  defaults <- key "defaults" (settings maxWordLength) at json
  choices <- key "choices" (choicesOf maxWordLength) at json
  score <- key "score" scoreOf at json
  allowRepeatedWords <- key "allowRepeatedWords" boolean at json
  let
    offered :: forall a. Eq a => String -> a -> Array a -> Either ConfigError Unit
    offered name value options =
      check (Array.elem value options) (child (child at "defaults") name)
        "choices にある値から選んでください"
  offered "control" defaults.control choices.control
  offered "timeLimitSeconds" defaults.timeLimitSeconds choices.timeLimitSeconds
  offered "refill" defaults.refill choices.refill
  offered "board" defaults.board choices.board
  offered "minWordLength" defaults.minWordLength choices.minWordLength
  offered "hints" defaults.hints choices.hints
  check (defaults.refill /= Unlimited || defaults.timeLimitSeconds /= Nothing)
    (child (child at "defaults") "refill")
    "無制限にできるのは、timeLimitSeconds があるときだけです"
  pure { defaults, choices, maxWordLength, score, allowRepeatedWords }
  where
  settings maxWordLength at json = do
    control <- key "control" controlOf at json
    timeLimitSeconds <- key "timeLimitSeconds" (nullable (atLeast 1)) at json
    refill <- key "refill" amount at json
    board <- key "board" boardSize at json
    minWordLength <- key "minWordLength" (within 1 maxWordLength) at json
    hints <- key "hints" amount at json
    pure { control, timeLimitSeconds, refill, board, minWordLength, hints }

  choicesOf maxWordLength at json = do
    control <- key "control" (array controlOf) at json
    timeLimitSeconds <- key "timeLimitSeconds" (array (nullable (atLeast 1))) at json
    refill <- key "refill" (array amount) at json
    board <- key "board" (array boardSize) at json
    minWordLength <- key "minWordLength" (array (within 1 maxWordLength)) at json
    hints <- key "hints" (array amount) at json
    pure { control, timeLimitSeconds, refill, board, minWordLength, hints }

  controlOf at json = string at json >>= case _ of
    "trace" -> Right Trace
    _ -> Left (ConfigError at (OutOfRange "\"trace\" にしてください"))

  scoreOf at json = do
    exponent <- key "exponent" (within 0 5) at json
    coefficient <- key "coefficient" (atLeast 1) at json
    pure { exponent, coefficient }

  boardSize at json = do
    columns <- key "columns" (within 1 20) at json
    rows <- key "rows" (within 1 20) at json
    pure { columns, rows }

parseTiles :: String -> Either ConfigError Tiles
parseTiles = parseFile configPaths.tiles \at json -> do
  script <- key "script" string at json
  tiles <- key "tiles" (array tile) at json
  enlarge <- key "enlarge" letterMap at json
  let letters = map _.letter tiles
  check (Array.length (Array.nub letters) == Array.length letters) (child at "tiles")
    "同じ文字が2回以上あります"
  check (sum (map _.weight tiles) > 0) (child at "tiles")
    "weight が1以上の文字を、少なくとも1つ書いてください"
  pure { script, tiles, enlarge }
  where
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
  vanishMs <- key "vanishMs" (atLeast 0) at json
  fallMs <- key "fallMs" (atLeast 0) at json
  shakeMs <- key "shakeMs" (atLeast 0) at json
  minTilePx <- key "minTilePx" (atLeast 1) at json
  maxTilePx <- key "maxTilePx" (atLeast minTilePx) at json
  hitRadius <- key "hitRadius" number at json
  check (hitRadius > 0.0 && hitRadius <= 0.5) (child at "hitRadius") "0より大きく0.5以下にしてください"
  pure { vanishMs, fallMs, shakeMs, minTilePx, maxTilePx, hitRadius }

parseText :: String -> Either ConfigError Text
parseText = parseFile configPaths.text \at json -> do
  let text name = key name string at json
  title <- text "title"
  score <- text "score"
  wordCount <- text "wordCount"
  refillLeft <- text "refillLeft"
  refillUnlimited <- text "refillUnlimited"
  restart <- text "restart"
  guide <- text "guide"
  made <- text "made"
  notInDictionary <- text "notInDictionary"
  alreadyUsed <- text "alreadyUsed"
  tooShort <- text "tooShort"
  tooLong <- text "tooLong"
  invalidPath <- text "invalidPath"
  pure
    { title
    , score
    , wordCount
    , refillLeft
    , refillUnlimited
    , restart
    , guide
    , made
    , notInDictionary
    , alreadyUsed
    , tooShort
    , tooLong
    , invalidPath
    }

parseDictionaryInfo :: String -> Either ConfigError DictionaryInfo
parseDictionaryInfo = parseFile configPaths.dictionary \at json -> do
  wordList <- key "wordList" string at json
  name <- key "name" string at json
  version <- key "version" string at json
  notice <- key "notice" string at json
  pure { wordList, name, version, notice }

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
    Nothing -> Left (ConfigError (child at name) Missing)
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
