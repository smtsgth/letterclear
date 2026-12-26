-- | JSON を、項目の場所を覚えながら読むための小さな部品。誤りは、ファイル名と項目名つきで返す。
module Core.Config.Decode
  ( ConfigError(..)
  , Decoder
  , Location
  , Problem(..)
  , class Strings
  , array
  , atLeast
  , boolean
  , check
  , child
  , describeError
  , int
  , key
  , nullable
  , number
  , object
  , oneLetter
  , parseFile
  , string
  , strings
  , stringsOf
  , within
  ) where

import Prelude

import Data.Argonaut.Core (Json, toArray, toBoolean, toNumber, toObject, toString)
import Data.Argonaut.Core as Json
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), maybe)
import Data.String.CodePoints as String
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.TraversableWithIndex (traverseWithIndex)
import Foreign.Object (Object)
import Foreign.Object as Object
import Prim.Row (class Cons, class Lacks) as Row
import Prim.RowList (class RowToList, Cons, Nil, RowList)
import Record as Record
import Type.Proxy (Proxy(..))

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

describeError :: ConfigError -> String
describeError (ConfigError { file, field } problem) =
  file <> (if field == "" then "" else " の " <> field) <> ": " <> case problem of
    InvalidJson message -> "JSON として読めません(" <> message <> ")"
    Absent -> "項目がありません"
    WrongType expected -> expected <> "を書いてください"
    OutOfRange rule -> rule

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
