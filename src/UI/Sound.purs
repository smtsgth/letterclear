-- | 音を鳴らす。PureScript のライブラリにない Web Audio だけを JavaScript で補う。
module UI.Sound
  ( followVisibility
  , playMusic
  , playEffect
  ) where

import Prelude

import Core.Sound (Note, Score, Sound, Tune)
import Data.Array as Array
import Effect (Effect)

foreign import playNotes :: Number -> Array Note -> Effect Unit
foreign import playTunes :: Number -> Array Score -> Effect Unit

-- | 画面が隠れたら曲を止め、戻ったら続ける。
foreign import followVisibility :: Effect Unit

playEffect :: Sound -> Score -> Effect Unit
playEffect sound score = playNotes sound.effectVolume score.notes

-- | 曲を順に、終わりなく流す。空なら止める。
playMusic :: Sound -> Array Tune -> Effect Unit
playMusic sound tunes = playTunes sound.musicVolume (tunes >>= \tune -> Array.replicate tune.repeat tune.score)
