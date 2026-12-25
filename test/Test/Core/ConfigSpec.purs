module Test.Core.ConfigSpec (spec) where

import Prelude

import Core.Config (Amount(..), ConfigError(..), Problem(..), Sources, offers, parseConfig, parseRules, parseTiles)
import Core.Dictionary (parse)
import Core.Dictionary (contains) as Dictionary
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), Replacement(..), contains, replace, split)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile)
import Test.Fixture (failLeft, readSources, shipped)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual, shouldSatisfy)

spec :: Spec Unit
spec = describe "Core.Config" do
  it "同梱の設定と単語の一覧をすべて読める" do
    config <- shipped
    source <- liftEffect (readTextFile UTF8 ("public/" <> config.dictionary.wordList))
    void (failLeft (parse config.tiles source))

  it "やさしい語は、すべて単語の一覧にある" do
    config <- shipped
    source <- liftEffect (readTextFile UTF8 ("public/" <> config.dictionary.wordList))
    easy <- liftEffect (readTextFile UTF8 ("public/" <> config.dictionary.easyWordList))
    dictionary <- failLeft (parse config.tiles source)
    let list = Array.filter (_ /= "") (split (Pattern "\n") easy)
    Array.length list `shouldSatisfy` (_ > 0)
    Array.filter (not <<< Dictionary.contains dictionary) list `shouldEqual` []

  it "補充の無制限は、制限時間があるときだけ認める" do
    { rules } <- shipped
    let endless = rules.defaults { refill = Unlimited }
    offers rules rules.defaults `shouldEqual` true
    offers rules endless `shouldEqual` false
    offers rules (endless { timeLimitSeconds = Just 60 }) `shouldEqual` true
    offers rules (rules.defaults { hints = Limited 99 }) `shouldEqual` false

  it "単語の一覧に、除外する語が入っていない" do
    config <- shipped
    source <- liftEffect (readTextFile UTF8 ("public/" <> config.dictionary.wordList))
    excluded <- liftEffect (readTextFile UTF8 "dict/exclude.txt")
    dictionary <- failLeft (parse config.tiles source)
    Array.filter (Dictionary.contains dictionary) (split (Pattern "\n") excluded) `shouldEqual` []

  it "項目の不足を、項目名つきで拒む" $
    rejects parseRules _.rules "\"maxWordLength\": 8," "" "maxWordLength" (_ == Absent)

  it "型違いを、項目名つきで拒む" $
    rejects parseRules _.rules "\"exponent\": 2" "\"exponent\": \"2\"" "score.exponent" isWrongType

  it "小数を整数として読まない" $
    rejects parseRules _.rules "\"exponent\": 2" "\"exponent\": 2.5" "score.exponent" isWrongType

  it "範囲外を、項目名つきで拒む" $
    rejects parseRules _.rules "\"columns\": 5, \"rows\": 6 }," "\"columns\": 0, \"rows\": 6 }," "defaults.board.columns" isOutOfRange

  it "最短が最長を超える設定を拒む" $
    rejects parseRules _.rules "\"maxWordLength\": 8" "\"maxWordLength\": 1" "defaults.minWordLength" isOutOfRange

  it "選択肢にない初期値を拒む" $
    rejects parseRules _.rules "\"refill\": 30," "\"refill\": 31," "defaults.refill" isOutOfRange

  it "制限時間なしで補充を無制限にする設定を拒む" $
    rejects parseRules _.rules "\"refill\": 30," "\"refill\": \"unlimited\"," "defaults.refill" isOutOfRange

  it "知らない操作の名前を拒む" $
    rejects parseRules _.rules "\"control\": \"trace\"" "\"control\": \"shake\"" "defaults.control" isOutOfRange

  it "駒の文字が2文字なら拒む" $
    rejects parseTiles _.tiles "\"letter\": \"あ\"" "\"letter\": \"ああ\"" "tiles.1番目.letter" isOutOfRange

  it "複数のファイルの誤りをまとめて返す" do
    sources <- readSources
    case parseConfig sources { rules = "{", text = "{}" } of
      Left errors -> Array.length errors `shouldEqual` 2
      Right _ -> fail "誤りを見つけられなかった"
  where
  isWrongType = case _ of
    WrongType _ -> true
    _ -> false
  isOutOfRange = case _ of
    OutOfRange _ -> true
    _ -> false

  rejects
    :: forall a
     . (String -> Either ConfigError a)
    -> (Sources -> String)
    -> String
    -> String
    -> String
    -> (Problem -> Boolean)
    -> Aff Unit
  rejects parser pick from to field expected = do
    source <- pick <$> readSources
    source `shouldSatisfy` contains (Pattern from)
    case parser (replace (Pattern from) (Replacement to) source) of
      Right _ -> fail "誤りを見つけられなかった"
      Left (ConfigError at problem) -> do
        at.field `shouldEqual` field
        unless (expected problem) (fail (show (ConfigError at problem)))
