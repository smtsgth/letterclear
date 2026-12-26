-- | 端末のブラウザ内への保存。保存できない環境でも、遊べなくなることはない。
module App.Storage
  ( Prefs
  , Saved
  , Slot
  , game
  , load
  , prefs
  , records
  , remove
  , save
  ) where

import Prelude

import Core.Config (Control, Settings)
import Core.Records (Records)
import Core.State (State)
import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, parseJson)
import Data.Argonaut.Encode (class EncodeJson, encodeJson)
import Data.Either (either, hush)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Exception (try)
import Web.HTML (window)
import Web.HTML.Window (localStorage)
import Web.Storage.Storage as Storage

-- | 保存する場所の名前と、そこに入る値の型。
newtype Slot :: Type -> Type
newtype Slot a = Slot String

-- | background がないときは、一覧の先頭の背景。
-- | music は曲の id か "off"。ないときは、すべての曲を順に流す。
-- | design は柄の id か "mixed"。ないときは、一覧の先頭の柄。
-- | musicStep と soundStep は音量の段。ないときは、設定ファイルの初期値。
type Prefs =
  { settings :: Maybe Settings
  , sound :: Boolean
  , soundStep :: Maybe Int
  , music :: Maybe String
  , musicStep :: Maybe Int
  , seenHowTo :: Array Control
  , background :: Maybe String
  , design :: Maybe String
  }

type Saved = { settings :: Settings, state :: State }

prefs :: Slot Prefs
prefs = Slot "letterclear.prefs"

records :: Slot Records
records = Slot "letterclear.records"

game :: Slot Saved
game = Slot "letterclear.game"

-- | 保存がないとき、読めないとき、形が古いときは Nothing。
load :: forall a. DecodeJson a => Slot a -> Effect (Maybe a)
load (Slot name) = do
  source <- try (window >>= localStorage >>= Storage.getItem name)
  pure (either (const Nothing) (_ >>= decode) source)
  where
  decode text = hush (parseJson text >>= decodeJson)

save :: forall a. EncodeJson a => Slot a -> a -> Effect Unit
save (Slot name) value =
  void (try (window >>= localStorage >>= Storage.setItem name (stringify (encodeJson value))))

remove :: forall a. Slot a -> Effect Unit
remove (Slot name) = void (try (window >>= localStorage >>= Storage.removeItem name))
