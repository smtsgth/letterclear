module Test.Core.SoundSpec (spec) where

import Prelude

import Core.Config (ConfigError(..))
import Core.Sound (Sound, parseSound)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Effect.Aff (Aff)
import Test.Fixture (failLeft, shipped)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual, shouldSatisfy)

spec :: Spec Unit
spec = describe "Core.Sound" do
  it "譜面を、鳴らす時刻と高さに直す" do
    sound <- failLeft (tune "A4 -:0.5 A3+C#5:0.5 | A#4:2" "A4:4")
    notes sound `shouldEqual`
      [ { at: 0, seconds: 500, hertz: 440 }
      , { at: 0, seconds: 2000, hertz: 440 }
      , { at: 750, seconds: 250, hertz: 220 }
      , { at: 750, seconds: 250, hertz: 554 }
      , { at: 1000, seconds: 1000, hertz: 466 }
      ]
    map _.score.seconds sound.tunes `shouldEqual` [ 2.0 ]

  it "短いパートを、最後まで繰り返す" do
    sound <- failLeft (tune "-:4" "A4 -")
    map _.at (notes sound) `shouldEqual` [ 0, 1000 ]

  it "割り切れない長さのパートを拒む" $
    rejects "tunes.1番目.parts" (tune "A4:4" "A4:3")

  it "読めない音を拒む" do
    rejects "tunes.1番目.parts.1番目.notes" (tune "H4" "A4")
    rejects "tunes.1番目.parts.1番目.notes" (tune "A4:0" "A4")
    rejects "tunes.1番目.parts.1番目.notes" (tune "A" "A4")

  it "同梱の曲は10曲あり、どれも15秒以上で、音の高さが楽器の範囲にある" do
    { sound } <- shipped
    Array.length sound.tunes `shouldEqual` 10
    Array.filter (\one -> one.score.seconds < 15.0) sound.tunes `shouldEqual` []
    let pitches = sound.tunes >>= _.score.notes
    pitches `shouldSatisfy` Array.all (\note -> note.hertz > 60.0 && note.hertz < 2100.0)
  where
  notes :: Sound -> Array { at :: Int, seconds :: Int, hertz :: Int }
  notes sound = sound.tunes >>= _.score.notes >>> map \note ->
    { at: Int.round (note.at * 1000.0), seconds: Int.round (note.seconds * 1000.0), hertz: Int.round note.hertz }

  rejects :: String -> Either ConfigError Sound -> Aff Unit
  rejects field = case _ of
    Right _ -> fail "誤りを見つけられなかった"
    Left (ConfigError at _) -> at.field `shouldEqual` field

  -- 毎分120拍なので、1拍は0.5秒
  tune first second = parseSound "sound.json"
    ( """{"volumeSteps":10,"musicVolume":1,"musicStep":5,"effectVolume":1,"effectStep":5,"instruments":{"suzu":{"kind":"struck","gain":1,"params":{"decay":1,"partials":1,"stretch":1,"click":0}}},"effects":{"""
        <> effects
        <> """},"tunes":[{"id":"a","name":"a","repeat":1,"tempo":120,"parts":[{"instrument":"suzu","notes":""""
        <> first
        <> """"},{"instrument":"suzu","notes":""""
        <> second
        <> """"}]}]}"""
    )
  effects = Array.intercalate "," (map effect [ "start", "place", "made", "rejected", "hint", "over" ])
  effect name = "\"" <> name <> """":{"tempo":60,"parts":[{"instrument":"suzu","notes":"A4"}]}"""
