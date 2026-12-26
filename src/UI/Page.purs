-- | web-html 4.1.1 の visibilityState は、誤って readyState を返すので使えない。
module UI.Page (isHidden) where

import Effect (Effect)

-- | 別のタブやアプリに切り替えられ、画面が見えていないか。
foreign import isHidden :: Effect Boolean
