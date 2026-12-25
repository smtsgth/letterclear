-- | なぞる操作。8方向に隣り合う駒をつないで単語を作る。
module Core.Mode.Trace
  ( play
  , start
  , words
  ) where

import Prelude

import Core.Board (Supply, empty, refill, remove, settle)
import Core.Config (Amount(..))
import Core.Path (Path, validate)
import Core.Search (makeable)
import Core.State (Event(..), Rejection(..), Setup, State, award, fresh, isNew, judge, lengths)
import Data.Bifunctor (lmap)
import Data.Either (Either)
import Data.Set (Set)
import Data.String (joinWith)

-- | 最初に並べる駒は、補充の数に含めない。
start :: Setup -> Supply -> State
start setup supply = fresh filled.board (filled.supply { remaining = supply.remaining })
  where
  filled = refill setup.tiles.tiles (empty setup.settings.board) (supply { remaining = Unlimited })

play :: Setup -> State -> Path -> Either Rejection (Array Event)
play setup state path = do
  tiles <- lmap InvalidPath (validate (lengths setup) state.board path)
  made <- judge setup state (joinWith "" (map _.letter tiles))
  let
    ids = map _.id tiles
    filled = refill setup.tiles.tiles (settle (remove ids state.board)) state.supply
  pure
    [ Cleared { made, ids }
    , Settled (award made state { board = filled.board, supply = filled.supply })
    ]

-- | まだ使っておらず、今の盤面で作れる単語。
words :: Setup -> State -> Set String
words setup state = makeable (lengths setup) setup.dictionary (isNew setup state) state.board
