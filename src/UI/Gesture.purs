-- | 押す、動かす、離すという操作を、駒の選択に直す。
module UI.Gesture
  ( Gesture
  , Outcome
  , cancel
  , Swapping
  , idle
  , move
  , press
  , release
  , swapMove
  , swapRelease
  ) where

import Prelude

import Core.Board (Pos)
import Core.Mode.Swap (neighbours)
import Core.Path (Path, adjacent)
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))

-- | pressed は、押したまま、まだ別の駒へ動いていない間の駒。
type Gesture = { selection :: Path, pressed :: Maybe Pos, tracing :: Boolean }

type Outcome = { gesture :: Gesture, submit :: Maybe Path }

idle :: Gesture
idle = { selection: [], pressed: Nothing, tracing: false }

-- | 途中で操作が途切れたとき。なぞっていた選択だけを捨てる。
cancel :: Gesture -> Gesture
cancel gesture
  | gesture.tracing = idle
  | otherwise = gesture { pressed = Nothing }

-- | 盤面の外(駒のない場所を含む)を押したら、選択をやめる。
press :: Maybe Pos -> Gesture -> Gesture
press Nothing _ = idle
press pressed gesture = gesture { pressed = pressed, tracing = false }

move :: Pos -> Gesture -> Gesture
move pos gesture = case gesture.pressed of
  Just first
    | first /= pos -> { selection: trace pos [ first ], pressed: Nothing, tracing: true }
  _
    | gesture.tracing -> gesture { selection = trace pos gesture.selection }
    | otherwise -> gesture

-- | 1つ前の駒に戻れば最後の駒を外し、隣の新しい駒なら足す。
trace :: Pos -> Path -> Path
trace pos path
  | Array.last (Array.dropEnd 1 path) == Just pos = Array.dropEnd 1 path
  | Array.elem pos path = path
  | (adjacent pos <$> Array.last path) == Just true = Array.snoc path pos
  | otherwise = path

release :: Gesture -> Outcome
release gesture = case gesture.pressed of
  Just pos -> tap pos gesture.selection
  Nothing
    | gesture.tracing -> submit gesture.selection
    | otherwise -> { gesture, submit: Nothing }

tap :: Pos -> Path -> Outcome
tap pos selection
  | Array.last selection == Just pos = submit selection
  | otherwise = { gesture: idle { selection = next }, submit: Nothing }
      where
      next = case Array.elemIndex pos selection, Array.last selection of
        Just index, _ -> Array.take (index + 1) selection
        _, Just last | adjacent last pos -> Array.snoc selection pos
        _, _ -> [ pos ]

-- | 1文字だけなら、判定せずに選択をやめる。
submit :: Path -> Outcome
submit path = { gesture: idle, submit: if Array.length path > 1 then Just path else Nothing }

-- 自動判定の操作。選択は、先にタップした1つの駒だけになる。

type Swapping = { gesture :: Gesture, swap :: Maybe (Tuple Pos Pos) }

-- | 押したまま上下左右の隣へ動かしたら、離すのを待たずに入れ替える。
swapMove :: Pos -> Gesture -> Swapping
swapMove pos gesture = case gesture.pressed of
  Just first | neighbours first pos -> { gesture: idle, swap: Just (Tuple first pos) }
  _ -> { gesture, swap: Nothing }

-- | 隣り合う2つの駒を順にタップしたら入れ替える。隣でなければ選び直す。
swapRelease :: Gesture -> Swapping
swapRelease gesture = case gesture.pressed, gesture.selection of
  Nothing, _ -> { gesture, swap: Nothing }
  Just pos, [ first ]
    | first == pos -> { gesture: idle, swap: Nothing }
    | neighbours first pos -> { gesture: idle, swap: Just (Tuple first pos) }
  Just pos, _ -> { gesture: idle { selection = [ pos ] }, swap: Nothing }
