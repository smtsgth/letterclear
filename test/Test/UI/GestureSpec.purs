module Test.UI.GestureSpec (spec) where

import Prelude

import Core.Board (Pos)
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import UI.Geometry (cellAt, cellsBetween)
import UI.Gesture (Gesture, Outcome, idle, move, press, release, swapMove, swapRelease)

spec :: Spec Unit
spec = do
  describe "UI.Gesture" do
    it "なぞって離すと判定する" do
      (drag [ a, b, c ] idle).submit `shouldEqual` Just [ a, b, c ]
    it "1つ前に戻ると最後の駒を外す" do
      (drag [ a, b, c, b ] idle).submit `shouldEqual` Just [ a, b ]
    it "最初の駒まで戻って離すと、判定しない" do
      let outcome = drag [ a, b, a ] idle
      outcome.submit `shouldEqual` Nothing
      outcome.gesture.selection `shouldEqual` []
    it "離れた駒と選択済みの駒は、なぞっても足さない" do
      (drag [ a, b, far, c, a ] idle).submit `shouldEqual` Just [ a, b, c ]
    it "タップで1個ずつ選び、最後の駒をもう一度タップすると判定する" do
      let selected = taps [ a, b, c ]
      selected.selection `shouldEqual` [ a, b, c ]
      (drag [ c ] selected).submit `shouldEqual` Just [ a, b, c ]
    it "途中の駒をタップすると、そこまで戻す" do
      (taps [ a, b, c, a ]).selection `shouldEqual` [ a ]
    it "隣り合わない駒をタップすると、選び直す" do
      (taps [ a, b, far ]).selection `shouldEqual` [ far ]
    it "1文字だけの選択をタップすると、選択をやめる" do
      (taps [ a, a ]).selection `shouldEqual` []
    it "盤面の外を押すと、選択をやめる" do
      (press Nothing (taps [ a, b ])).selection `shouldEqual` []
    it "タップで選んだ後になぞり始めると、前の選択を捨てる" do
      (drag [ b, c ] (taps [ a ])).submit `shouldEqual` Just [ b, c ]
  describe "UI.Gesture の自動判定" do
    it "上下左右の隣へ払うと、離す前に入れ替える" do
      (swapMove right (press (Just a) idle)).swap `shouldEqual` Just (Tuple a right)
    it "斜めへ払っても入れ替えない" do
      (swapMove b (press (Just a) idle)).swap `shouldEqual` Nothing
    it "隣り合う2つを順にタップすると入れ替える" do
      let first = swapRelease (press (Just a) idle)
      first.swap `shouldEqual` Nothing
      first.gesture.selection `shouldEqual` [ a ]
      (swapRelease (press (Just right) first.gesture)).swap `shouldEqual` Just (Tuple a right)
    it "隣でない駒をタップすると選び直し、同じ駒なら選択をやめる" do
      let first = (swapRelease (press (Just a) idle)).gesture
      (swapRelease (press (Just b) first)).gesture.selection `shouldEqual` [ b ]
      (swapRelease (press (Just a) first)).gesture.selection `shouldEqual` []
  describe "UI.Geometry" do
    it "下の段を0として、マスを求める" do
      cellAt 0.44 size box { x: 30.0, y: 10.0 } `shouldEqual` Just (at 1 1)
      cellAt 0.44 size box { x: 30.0, y: 41.0 } `shouldEqual` Nothing
      cellAt 0.44 size box { x: 20.5, y: 20.5 } `shouldEqual` Nothing
    it "速く動かしても途中のマスを拾う" do
      let cells = cellsBetween 0.44 size box { x: 10.0, y: 30.0 } { x: 50.0, y: 30.0 }
      (foldl (flip move) (press (Just (at 0 0)) idle) cells).selection `shouldEqual` [ at 0 0, at 1 0, at 2 0 ]
  where
  size = { columns: 3, rows: 2 }
  box = { left: 0.0, bottom: 40.0, width: 60.0 }

at :: Int -> Int -> Pos
at column row = { column, row }

a :: Pos
a = at 0 0

b :: Pos
b = at 1 1

c :: Pos
c = at 1 2

right :: Pos
right = at 1 0

far :: Pos
far = at 4 4

drag :: Array Pos -> Gesture -> Outcome
drag path gesture = release (foldl enter (press Nothing gesture) path)
  where
  enter state pos
    | state == idle = press (Just pos) gesture
    | otherwise = move pos state

taps :: Array Pos -> Gesture
taps = foldl (\gesture pos -> (drag [ pos ] gesture).gesture) idle
