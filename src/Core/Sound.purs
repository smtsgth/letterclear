-- | 楽器、効果音、曲の設定。譜面の文字列を、鳴らす時刻と高さの一覧に直す。
module Core.Sound
  ( Effects
  , Instrument
  , Note
  , Score
  , Sound
  , Tune
  , parseSound
  ) where

import Prelude

import Core.Config.Decode (ConfigError(..), Decoder, Problem(..), array, atLeast, check, child, key, number, object, parseFile, string, within)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, maximum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number (fromString, pow, round)
import Data.Ord (abs)
import Data.String (Pattern(..), split)
import Data.String.CodeUnits (charAt, drop, take)
import Data.Traversable (traverse)
import Data.TraversableWithIndex (traverseWithIndex)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object

-- | params の意味は、音を作る UI/Synth.js の kind ごとに違う。
type Instrument = { id :: String, kind :: String, gain :: Number, params :: Object Number }

-- | at と seconds は秒、hertz は音の高さ。
type Note = { at :: Number, seconds :: Number, hertz :: Number, instrument :: Instrument }

-- | 時刻の順に並べた音と、全体の長さ(秒)。
type Score = { notes :: Array Note, seconds :: Number }

type Effects =
  { start :: Score
  , place :: Score
  , made :: Score
  , rejected :: Score
  , hint :: Score
  , over :: Score
  }

-- | repeat は、順に流すときに続けて繰り返す回数。
type Tune = { id :: String, name :: String, repeat :: Int, score :: Score }

-- | musicVolume と effectVolume は、音量をいちばん上の段(volumeSteps)にしたときの大きさ。
type Sound =
  { volumeSteps :: Int
  , musicVolume :: Number
  , musicStep :: Int
  , effectVolume :: Number
  , effectStep :: Int
  , effects :: Effects
  , tunes :: Array Tune
  }

parseSound :: String -> String -> Either ConfigError Sound
parseSound file = parseFile file \at json -> do
  volumeSteps <- key "volumeSteps" (atLeast 1) at json
  musicVolume <- key "musicVolume" volume at json
  musicStep <- key "musicStep" (within 0 volumeSteps) at json
  effectVolume <- key "effectVolume" volume at json
  effectStep <- key "effectStep" (within 0 volumeSteps) at json
  instruments <- key "instruments" (\a j -> object a j >>= traverseWithIndex (\id -> instrument id (child a id))) at json
  effects <- key "effects" (effectsOf (scoreOf instruments)) at json
  tunes <- key "tunes" (array (tune (scoreOf instruments))) at json
  let ids = map _.id tunes
  check (Array.length (Array.nub ids) == Array.length ids) (child at "tunes") "同じ id が2回以上あります"
  pure { volumeSteps, musicVolume, musicStep, effectVolume, effectStep, effects, tunes }
  where
  volume at json = do
    value <- number at json
    check (value >= 0.0 && value <= 1.0) at "0以上1以下にしてください"
    pure value

  effectsOf score at json = do
    start <- key "start" score at json
    place <- key "place" score at json
    made <- key "made" score at json
    rejected <- key "rejected" score at json
    hint <- key "hint" score at json
    over <- key "over" score at json
    pure { start, place, made, rejected, hint, over }

  tune score at json = do
    id <- key "id" string at json
    name <- key "name" string at json
    times <- key "repeat" (atLeast 1) at json
    parsed <- score at json
    pure { id, name, repeat: times, score: parsed }

instrument :: String -> Decoder Instrument
instrument id at json = do
  kind <- key "kind" string at json
  gain <- key "gain" number at json
  names <- case Object.lookup kind needed of
    Just names -> Right names
    Nothing -> Left (ConfigError (child at "kind") (OutOfRange "\"string\"、\"wind\"、\"drum\"、\"struck\" のどれかにしてください"))
  params <- key "params" (\a j -> Object.fromFoldable <$> traverse (\name -> Tuple name <$> key name number a j) names) at json
  pure { id, kind, gain, params }
  where
  needed = Object.fromHomogeneous
    { string: [ "decay", "brightness", "pluck", "drive" ]
    , wind: [ "attack", "release", "breath", "vibrato", "overtone" ]
    , drum: [ "decay", "bend", "bendTime", "click" ]
    , struck: [ "decay", "partials", "stretch", "click" ]
    }

-- | 短いパートは、最も長いパートの終わりまで繰り返す。
scoreOf :: Object Instrument -> Decoder Score
scoreOf instruments at json = do
  tempo <- key "tempo" (atLeast 1) at json
  parts <- key "parts" (array part) at json
  let
    beats = fromMaybe 0.0 (maximum (map _.beats parts))
    beat = 60.0 / Int.toNumber tempo
    fits one = let times = beats / one.beats in abs (times - round times) < 0.001
    sounding one = do
      times <- Array.range 0 (Int.round (beats / one.beats) - 1)
      note <- one.notes
      pure
        { at: (Int.toNumber times * one.beats + note.at) * beat
        , seconds: note.beats * beat
        , hertz: note.hertz
        , instrument: one.instrument
        }
  check (Array.all (\one -> one.beats > 0.0 && fits one) parts) (child at "parts")
    "短いパートの長さは、最も長いパートをちょうど割り切るようにしてください"
  pure { notes: Array.sortWith _.at (parts >>= sounding), seconds: beats * beat }
  where
  part partAt partJson = do
    id <- key "instrument" string partAt partJson
    found <- maybe (Left (ConfigError (child partAt "instrument") (OutOfRange "instruments にある名前から選んでください"))) Right
      (Object.lookup id instruments)
    source <- key "notes" string partAt partJson
    case readNotes source of
      Left token -> Left (ConfigError (child partAt "notes") (OutOfRange ("「" <> token <> "」を音として読めません")))
      Right { notes, beats } -> Right { instrument: found, notes, beats }

type Written = { at :: Number, beats :: Number, hertz :: Number }

-- | 「A4:2」は A4 を2拍、「A4+E5」は和音、「-」は休み。長さを省くと1拍。「|」は区切りで、意味はない。
-- | 読めなければ、その部分を返す。
readNotes :: String -> Either String { notes :: Array Written, beats :: Number }
readNotes source = foldl step (Right { notes: [], beats: 0.0 }) tokens
  where
  tokens = Array.filter (\token -> token /= "" && token /= "|") (split (Pattern " ") source)

  step before token = do
    { notes, beats } <- before
    Tuple names length <- case split (Pattern ":") token of
      [ names ] -> Right (Tuple names 1.0)
      [ names, written ] -> case fromString written of
        Just length | length > 0.0 -> Right (Tuple names length)
        _ -> Left token
      _ -> Left token
    pitches <- if names == "-" then Right [] else maybe (Left token) Right (traverse pitch (split (Pattern "+") names))
    pure { notes: notes <> map { at: beats, beats: length, hertz: _ } pitches, beats: beats + length }

-- | 「C#4」「Eb5」のような音名を、A4 を 440Hz とした平均律の高さに直す。
pitch :: String -> Maybe Number
pitch name = do
  base <- Object.lookup (take 1 name) steps
  let
    shift = case charAt 1 name of
      Just '#' -> 1
      Just 'b' -> -1
      _ -> 0
  octave <- Int.fromString (drop (if shift == 0 then 1 else 2) name)
  pure (440.0 * pow 2.0 (Int.toNumber (base + shift + 12 * (octave - 4) - 9) / 12.0))
  where
  steps = Object.fromHomogeneous { "C": 0, "D": 2, "E": 4, "F": 5, "G": 7, "A": 9, "B": 11 }
