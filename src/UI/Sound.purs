-- | 効果音。PureScript のライブラリにない Web Audio だけを JavaScript で補う。
module UI.Sound (playNotes) where

import Prelude

import Effect (Effect)

-- | 音量、1音の長さ(ミリ秒)、高さ(Hz)の列。
foreign import playNotes :: Number -> Int -> Array Number -> Effect Unit
