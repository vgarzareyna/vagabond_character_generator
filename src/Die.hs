module Die where

import System.Random
import Control.Monad.IO.Class
import GHC.TypeNats

-- data DieType = D3 | D6 | D8 | D10 | D12 | D20
data DieMod  = Normal -- | Cummulative | Exploding | Countdown

data D4  (n :: Nat) = MkD4 
data D6  (n :: Nat) = MkD6 
data D8  (n :: Nat) = MkD8 
data D10 (n :: Nat) = MkD10
data D12 (n :: Nat) = MkD12
data D20 (n :: Nat) = MkD20

class DieClass die (n :: Nat) where
  minr :: die n -> Int ; minr _ = 1
  maxr :: die n -> Int
  
  roll :: (Monad m, MonadIO m) => die n -> m Int
  roll die = randomRIO ((minr die, maxr die))

instance DieClass (D4 )  4 where maxr _ = 4 
instance DieClass (D6 )  6 where maxr _ = 6 
instance DieClass (D8 )  8 where maxr _ = 8 
instance DieClass (D10) 10 where maxr _ = 10
instance DieClass (D12) 12 where maxr _ = 12
instance DieClass (D20) 20 where maxr _ = 20

data Result (n :: Nat) a = MkResult a

rollDie :: forall n die m . (Monad m, MonadIO m, DieClass die n) => die n -> DieMod -> m (Result n Int)
rollDie die _ = MkResult <$> roll die



