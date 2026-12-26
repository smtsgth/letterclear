-- | 音を鳴らす。PureScript のライブラリにない Web Audio だけを JavaScript で補う。
module UI.Sound
  ( followVisibility
  , playMusic
  , playEffect
  , setMusicVolume
  ) where

import Prelude

import Core.Sound (Note, Score, Tune)
import Data.Array as Array
import Effect (Effect)

foreign import playNotes :: Number -> Array Note -> Effect Unit
foreign import playTunes :: Number -> Array Score -> Effect Unit

-- | 画面が隠れたら曲を止め、戻ったら続ける。
foreign import followVisibility :: Effect Unit

-- | 流れている曲の音量を変える。
foreign import setMusicVolume :: Number -> Effect Unit

playEffect :: Number -> Score -> Effect Unit
playEffect volume score = playNotes volume score.notes

-- | 曲を順に、終わりなく流す。空なら止める。
playMusic :: Number -> Array Tune -> Effect Unit
playMusic volume tunes = playTunes volume (tunes >>= \tune -> Array.replicate tune.repeat tune.score)
