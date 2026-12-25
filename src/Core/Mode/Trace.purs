-- | なぞる操作。8方向に隣り合う駒をつないで単語を作る。
module Core.Mode.Trace
  ( hint
  , play
  , start
  , words
  ) where

import Prelude

import Core.Board (Supply, empty, refill, remove, settle)
import Core.Config (Amount(..), boardShape)
import Core.Path (Path, validate)
import Core.Search (makeable, paths)
import Core.State (Event(..), Rejection(..), Setup, State, award, fresh, isNew, judge, lengths)
import Data.Bifunctor (lmap)
import Data.Array as Array
import Data.Either (Either)
import Data.Foldable (oneOf)
import Data.Maybe (Maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String (joinWith)

-- | 最初に並べる駒は、補充の数に含めない。
start :: Setup -> Supply -> State
start setup supply = fresh setup filled.board (filled.supply { remaining = supply.remaining })
  where
  filled = refill setup.tiles.tiles (empty (boardShape setup.rules setup.settings)) (supply { remaining = Unlimited })

play :: Setup -> State -> Path -> Either Rejection (Array Event)
play setup state path = do
  tiles <- lmap InvalidPath (validate (lengths setup) state.board path)
  made <- judge setup state (joinWith "" (map _.letter tiles))
  let
    ids = map _.id tiles
    filled = refill setup.tiles.tiles (settle (remove ids state.board)) state.supply
  pure
    [ Cleared { made: [ made ], ids }
    , Settled (award made state { board = filled.board, supply = filled.supply })
    ]

-- | まだ使っておらず、今の盤面で作れる単語。
words :: Setup -> State -> Set String
words setup state = makeable (lengths setup) setup.dictionary (isNew setup state) state.board

-- | 作れる単語の、最初の2文字の場所。やさしい語を先に選ぶ。
hint :: Setup -> State -> Maybe Path
hint setup state = Array.take 2 <$> oneOf [ find (\word -> Set.member word setup.easy && isNew setup state word), find (isNew setup state) ]
  where
  find accept = Array.head (paths (lengths setup) setup.dictionary accept state.board)
