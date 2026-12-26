module Test.Core.GameSpec (spec) where

import Prelude

import Core.Board (Pos, gaps, placed)
import Core.Config (Amount(..), Control)
import Core.Config as Config
import Core.Game (Game, Move(..), final, hint, movesLeft, play, start, tick, timeUp)
import Core.Line (everywhere)
import Core.Mode.Swap (swaps)
import Core.Path (PathProblem(..))
import Core.State (Event(..), Rejection(..), Setup, isNew, lengths, points)
import Data.Argonaut.Decode (decodeJson, printJsonDecodeError)
import Data.Argonaut.Encode (encodeJson)
import Data.Array ((!!))
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Set as Set
import Data.String (joinWith)
import Data.Tuple (Tuple(..))
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Test.Fixture (boardOf, drawn, failLeft, setupWith, shipped)
import Test.QuickCheck (quickCheck', (<?>))
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)

spec :: Spec Unit
spec = do
  describe "Core.Game のなぞる操作" do
    it "得点は、文字数の2乗×10" do
      config <- shipped
      map (points config.rules.score) [ 2, 3, 4, 5 ] `shouldEqual` [ 40, 90, 160, 250 ]

    it "最初の盤面は埋まっていて、補充は減っていない" do
      game <- flip start 1 <$> setup Config.Trace
      Array.length (placed game.state.board) `shouldEqual` 30
      game.state.supply.remaining `shouldEqual` Limited 30

    it "単語を消すと、落ちて補充され、得点が入る" do
      game <- example Config.Trace [ "さくら", "いねこ", "ぬやま" ]
      next <- move (Trace neko) game
      next.state.score `shouldEqual` 40
      Array.length (placed next.state.board) `shouldEqual` 9
      next.state.supply.remaining `shouldEqual` Limited 28
      -- 仕様書の例のとおり、落ちた「く」と「さ」がつながる
      again <- move (Trace [ at 0 2, at 1 1, at 2 1 ]) next
      again.state.score `shouldEqual` 130

    it "辞書にない語、逆読み、無効な経路を拒む" do
      game <- example Config.Trace [ "さくら", "いねこ", "ぬやま" ]
      rejection (Trace [ at 0 0, at 1 0 ]) game `shouldEqual` Just (NotInDictionary "ぬや")
      rejection (Trace (Array.reverse neko)) game `shouldEqual` Just (NotInDictionary "こね")
      rejection (Trace [ at 1 1 ]) game `shouldEqual` Just (InvalidPath TooShort)

    it "同じ単語は1度だけ。設定で繰り返しを許せる" do
      game <- example Config.Trace [ "さくら", "いねこ", "ぬやま" ]
      let used = game { state { made = [ { word: "ねこ", points: 40 } ] } }
      rejection (Trace neko) used `shouldEqual` Just (AlreadyUsed "ねこ")
      rejection (Trace neko) (used { setup { rules { allowRepeatedWords = true } } }) `shouldEqual` Nothing

    it "まだ使っていない単語を作れなくなったら終わり" do
      game <- example Config.Trace [ "さくら", "いねこ", "ぬやま" ]
      movesLeft game `shouldEqual` 2
      movesLeft (game { state { made = [ { word: "ねこ", points: 40 }, { word: "さくら", points: 90 } ] } }) `shouldEqual` 0

  describe "Core.Game の自動判定" do
    it "入れ替えてできた単語を消し、落ちてできた単語も続けて消す" do
      game <- example Config.Swap [ "とけい", "さらく", "ぬやま" ]
      let dry = game { state { supply { remaining = Limited 0 } } }
      -- 「さくら」が消えると「とけい」は落ちるだけで、もう一度並ぶ
      result <- failLeft (play (Swap (at 1 1) (at 2 1)) dry)
      map name result `shouldEqual` [ "動く", "さくら", "落ちる", "とけい", "落ちる" ]
      let next = final result dry
      next.state.score `shouldEqual` 180
      drawn next.state.board `shouldEqual` [ "...", "...", "ぬやま" ]
      movesLeft next `shouldEqual` 0

    it "単語ができない入れ替えと、隣でない入れ替えを拒む" do
      game <- example Config.Swap [ "...", "さらく", "ぬやま" ]
      rejection (Swap (at 0 0) (at 1 0)) game `shouldEqual` Just NoWord
      rejection (Swap (at 0 1) (at 1 0)) game `shouldEqual` Just NotNeighbours
      rejection (Swap (at 0 1) (at 0 2)) game `shouldEqual` Just NotNeighbours
      movesLeft game `shouldEqual` 1

    it "長い単語を先に、同じ長さなら横を先に消す" do
      game <- example Config.Swap [ "さくら", "く..", "ら.." ]
      swaps game.setup game.state `shouldEqual` []
      wide <- example Config.Swap [ "さらく", "く..", "ら.." ]
      result <- failLeft (play (Swap (at 1 2) (at 2 2)) wide)
      map name (Array.take 2 result) `shouldEqual` [ "動く", "さくら" ]
      case result !! 1 of
        Just (Cleared { ids }) -> ids `shouldEqual` [ 6, 8, 7 ]
        _ -> pure unit

    it "繰り返しを許す設定でも、連鎖は止まる" do
      game <- example Config.Swap [ "さらく" ]
      let
        endless = game
          { setup { rules { allowRepeatedWords = true }, tiles { tiles = [ { letter: "さ", weight: 1 } ] } }
          , state { supply { remaining = Unlimited } }
          }
      result <- failLeft (play (Swap (at 1 0) (at 2 0)) endless)
      Array.length result `shouldEqual` 3

  describe "Core.Game の置く操作" do
    it "最初は半分のマスと5個の手持ちで始め、補充は減っていない" do
      game <- flip start 1 <$> setup Config.Place
      Array.length (placed game.state.board) `shouldEqual` 15
      Array.length game.state.hand `shouldEqual` 5
      game.state.supply.remaining `shouldEqual` Limited 30

    it "置いてできた単語だけを消し、落とさず、手持ちを1個足す" do
      game <- example Config.Place [ "とけい", "さ.ら", "..." ]
      let ready = game { state { hand = [ { id: 90, letter: "く" }, { id: 91, letter: "ま" } ] } }
      next <- move (Place 90 (at 1 1)) ready
      drawn next.state.board `shouldEqual` [ "とけい", "...", "..." ]
      next.state.score `shouldEqual` 90
      map _.id next.state.hand `shouldEqual` [ 91, 100 ]
      next.state.supply.remaining `shouldEqual` Limited 29

    it "補充なしでは手持ちがなく、最初の空きマスと同じ数の好きな文字を置いたら終わる" do
      prepared <- setup Config.Place
      let
        begin shape = start prepared { settings { refill = Limited 0, shape = shape } } 1
        playOut game = maybe game playOut do
          pos <- Array.head (gaps game.state.board)
          if movesLeft game == 0 then Nothing
          else case play (Write "さ" pos) game of
            Left _ -> Nothing
            Right events -> Just (final events game)
      (begin Nothing).state.hand `shouldEqual` []
      movesLeft (begin Nothing) `shouldEqual` 15
      -- 凸の5×6は26マス。半分に駒を置く
      movesLeft (begin (Just "convex")) `shouldEqual` 13
      movesLeft (playOut (begin Nothing)) `shouldEqual` 0
      movesLeft (start prepared { settings { refill = Limited 0 }, rules { modes { place { lettersPerGap = 0.5 } } } } 1) `shouldEqual` 7

    it "好きな文字で横と縦に1語ずつ作れ、得点を合わせて同時に消える" do
      game <- example Config.Place [ "さく.", "..く", "..だ" ]
      let
        ready = game
          { setup { settings { refill = Limited 0 }, tiles { tiles = [ { letter: "ん", weight: 1 }, { letter: "ら", weight: 1 } ] } }
          , state { supply { remaining = Limited 5 } }
          }
        letter = Write "ら" (at 2 2)
      cleared <- move letter ready
      drawn cleared.state.board `shouldEqual` [ "...", "...", "..." ]
      map _.word cleared.state.made `shouldEqual` [ "さくら", "らくだ" ]
      cleared.state.score `shouldEqual` 180
      movesLeft cleared `shouldEqual` 4
      map (_.hint) (hint ready) `shouldEqual` Just { cells: [ at 2 2 ], tile: Nothing, letter: Just "ら" }

    it "駒にない文字と、駒のあるマスや盤の外には書けない" do
      game <- example Config.Place [ "と.", ".." ]
      rejection (Write "ア" (at 0 0)) game `shouldEqual` Just CannotPlace
      rejection (Write "ん" (at 0 1)) game `shouldEqual` Just CannotPlace
      rejection (Write "ん" (at 9 0)) game `shouldEqual` Just CannotPlace

    it "欠けたマスには置けず、並びもそこで切れる" do
      game <- example Config.Place [ "さく×ら", "...." ]
      let ready = game { state { hand = [ { id: 90, letter: "ら" } ] } }
      rejection (Place 90 (at 2 1)) ready `shouldEqual` Just CannotPlace

    it "単語ができなくても置けて、駒のあるマスと盤の外には置けない" do
      game <- example Config.Place [ "と.", ".." ]
      let ready = game { state { hand = [ { id: 90, letter: "く" } ] } }
      next <- move (Place 90 (at 0 0)) ready
      drawn next.state.board `shouldEqual` [ "と.", "く." ]
      rejection (Place 90 (at 0 1)) ready `shouldEqual` Just CannotPlace
      rejection (Place 90 (at 5 0)) ready `shouldEqual` Just CannotPlace
      rejection (Place 7 (at 0 0)) ready `shouldEqual` Just CannotPlace

    it "手持ちか空きマスがなくなったら終わり" do
      game <- example Config.Place [ "と.", ".." ]
      movesLeft (game { state { hand = [] } }) `shouldEqual` 0
      full <- example Config.Place [ "とけ", "いら" ]
      movesLeft (full { state { hand = [ { id: 90, letter: "く" } ] } }) `shouldEqual` 0

  describe "Core.Game に共通の性質" do
    it "どの操作でも、同じ種と手順から同じ結果になり、最初の盤面に単語が並ばない" do
      games <- traverseControls
      liftEffect $ quickCheck' 20 \seed picks ->
        let
          check prepared =
            let
              begin = start prepared seed
              ended = foldl step begin (picks :: Array Int)
              again = foldl step (start prepared seed) picks
              lined = Array.any (isNew prepared begin.state <<< _.word) (everywhere (lengths prepared) begin.state.board)
            in
              ended.state.board == again.state.board
                && ended.state.score == again.state.score
                && (prepared.settings.control == Config.Trace || not lined)
        in
          Array.all check games <?> show { seed, picks }

  describe "Core.Game の時計" do
    it "経過した分だけ減り、0で時間切れになる" do
      prepared <- setup Config.Trace
      let game = start prepared { settings { timeLimitSeconds = Just 1 } } 1
      (tick 400 game).state.timeLeftMs `shouldEqual` Just 600
      timeUp (tick 999 game) `shouldEqual` false
      timeUp (tick 400 (tick 700 game)) `shouldEqual` true

    it "制限時間がなければ、時間切れにならない" do
      game <- flip start 1 <$> setup Config.Trace
      timeUp (tick 1000000 game) `shouldEqual` false

  describe "Core.Game のヒント" do
    it "なぞる操作では、やさしい語を先に選び、最初の2文字を示す" do
      game <- example Config.Trace [ "さくら", "いねこ", "ぬやま" ]
      let shown easy = map (_.hint) (hint game { setup { easy = Set.fromFoldable easy } })
      shown [ "ねこ" ] `shouldEqual` Just { cells: neko, tile: Nothing, letter: Nothing }
      shown [ "さくら" ] `shouldEqual` Just { cells: [ at 0 2, at 1 2 ], tile: Nothing, letter: Nothing }

    it "自動判定では、入れ替えると単語ができる2つを示す" do
      game <- example Config.Swap [ "さらく", "いぬま" ]
      map (_.hint) (hint game) `shouldEqual` Just { cells: [ at 1 1, at 2 1 ], tile: Nothing, letter: Nothing }

    it "置く操作では、手持ちの駒と置き場所を示す" do
      game <- example Config.Place [ "さく.", "..." ]
      map (_.hint) (hint game { state { hand = [ { id: 50, letter: "ま" }, { id: 51, letter: "ら" } ] } })
        `shouldEqual` Just { cells: [ at 2 1 ], tile: Just 51, letter: Nothing }

    it "形のある盤面でも、最初の駒は欠けたマスに入らない" do
      games <- traverseControls
      for_ games \prepared -> for_ prepared.rules.shapes \shape -> do
        let game = start prepared { settings { shape = Just shape.id } } 3
        Array.length (Array.filter (\{ pos } -> Array.elem pos game.state.board.missing) (placed game.state.board)) `shouldEqual` 0
        when (Array.null game.state.board.missing) (fail "欠けたマスがない")

    it "使うと1回減り、0回では出ない。出せるものがなければ減らない" do
      game <- example Config.Trace [ "さくら", "いねこ", "ぬやま" ]
      let left count = map (_.game.state.hintsLeft) (hint game { state { hintsLeft = count } })
      left (Limited 3) `shouldEqual` Just (Limited 2)
      left Unlimited `shouldEqual` Just Unlimited
      left (Limited 0) `shouldEqual` Nothing
      place <- example Config.Place [ "ぬ.", ".." ]
      map (_.hint) (hint place) `shouldEqual` Nothing

  describe "Core.State の保存" do
    it "JSON にして読み戻すと、同じ続きになる" do
      games <- map (flip start 7) <$> traverseControls
      for_ games \game -> do
        let used = tick 5 game { state { timeLeftMs = Just 60000 } }
        state <- failLeft (lmap printJsonDecodeError (decodeJson (encodeJson used.state)))
        when (state /= used.state) (fail "読み戻した状態が違う")
        when (step game 0 # \next -> next.state /= (step game { state = state { timeLeftMs = game.state.timeLeftMs } } 0).state)
          (fail "続きが違う")
  where
  neko = [ at 1 1, at 2 1 ]

  name = case _ of
    Moved _ -> "動く"
    Cleared { made } -> joinWith "" (map _.word made)
    Settled _ -> "落ちる"

  rejection chosen game = case play chosen game of
    Left problem -> Just problem
    Right _ -> Nothing

  move :: Move -> Game -> Aff Game
  move chosen game = flip final game <$> failLeft (play chosen game)

  -- できる手から1つ選んで進める
  step :: Game -> Int -> Game
  step game n = fromMaybe game do
    chosen <- case game.setup.settings.control of
      Config.Trace -> Just (Trace [ at (n `mod` 5) 0, at ((n + 1) `mod` 5) 0 ])
      Config.Swap -> swaps game.setup game.state !! 0 <#> \(Tuple a b) -> Swap a b
      Config.Place -> do
        tile <- game.state.hand !! (n `mod` 5)
        pos <- Array.head (gaps game.state.board)
        pure (Place tile.id pos)
    case play chosen game of
      Left _ -> Nothing
      Right events -> Just (final events game)

  setup :: Control -> Aff Setup
  setup control = do
    config <- shipped
    prepared <- setupWith config.tiles config [ "さくら", "とけい", "ねこ", "らくだ" ]
    pure prepared { settings { control = control } }

  traverseControls = do
    trace <- setup Config.Trace
    swap <- setup Config.Swap
    place <- setup Config.Place
    -- 作れる入れ替えのある盤面がすぐ見つかるよう、文字を絞る
    let few = map { letter: _, weight: 1 } [ "さ", "く", "ら", "と" ]
    pure [ trace, swap { tiles { tiles = few } }, place { tiles { tiles = few } } ]

  example :: Control -> Array String -> Aff Game
  example control lines = do
    prepared <- setup control
    let begin = start prepared { tiles { tiles = [ { letter: "ん", weight: 1 } ] } } 1
    pure begin { state { board = boardOf lines, supply { nextId = 100 } } }

at :: Int -> Int -> Pos
at column row = { column, row }
