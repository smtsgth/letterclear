module Test.Main (main) where

import Prelude

import Effect (Effect)
import Test.Core.BoardSpec as BoardSpec
import Test.Core.ConfigSpec as ConfigSpec
import Test.Core.DictionarySpec as DictionarySpec
import Test.Core.GameSpec as GameSpec
import Test.Core.LineSpec as LineSpec
import Test.Core.PathSpec as PathSpec
import Test.Core.RecordsSpec as RecordsSpec
import Test.Core.SearchSpec as SearchSpec
import Test.Core.SoundSpec as SoundSpec
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)
import Test.UI.GestureSpec as GestureSpec

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] do
  ConfigSpec.spec
  SoundSpec.spec
  BoardSpec.spec
  PathSpec.spec
  DictionarySpec.spec
  LineSpec.spec
  SearchSpec.spec
  GameSpec.spec
  RecordsSpec.spec
  GestureSpec.spec
