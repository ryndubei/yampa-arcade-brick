{-# LANGUAGE Arrows #-}
module SimpleGun
  ( Position2
  , Velocity2
  , GameInput(..)
  , SimpleGun
  , SimpleGunState(..)
  , simpleGun
  ) where

import Linear (V2(..))
import FRP.Yampa
import Control.Applicative

type Position2 = V2 Double
type Velocity2 = V2 Double

data SimpleGunState = SimpleGunState
  { sgsPos :: !Position2
  , sgsVel :: !Velocity2
  , sgsFired :: !(Event ())
  } deriving Show

instance Semigroup SimpleGunState where
  (<>) s1 s2@SimpleGunState{sgsPos, sgsVel} =
    SimpleGunState { sgsPos, sgsVel, sgsFired = sgsFired s1 <|> sgsFired s2 }

type SimpleGun = SF GameInput SimpleGunState

data GameInput = GameInput
  { leftButtonPress :: !(Event Position2)
  , rightButtonPress :: !(Event Position2)
  }

instance Semigroup GameInput where
  gi1 <> gi2 = GameInput
    -- latest events take priority
    { leftButtonPress = leftButtonPress gi2 <|> leftButtonPress gi1
    , rightButtonPress = rightButtonPress gi2 <|> rightButtonPress gi1
    }

instance Monoid GameInput where
  mempty = GameInput NoEvent NoEvent

gunAccMax :: Num a => a
gunAccMax = 2

gunSpeedMax :: Num a => a
gunSpeedMax = 1

-- | >>> map sgsPos $ embed (simpleGun (V2 0 0)) (mempty, [(0.1, Just (mempty { rightButtonPress = Event 0.5 })), (0.3, mempty)])
-- [V2 0.0 0.0,V2 0.0 0.0,V2 0.18 0.0]
simpleGun :: Position2 -> SimpleGun
simpleGun (V2 x0 y0) = proc gi -> do
  (V2 xd _) <- hold (V2 x0 y0) <<< arr rightButtonPress -< gi
  rec
    -- Controller
    let ad = 10 * (xd - x) - 5 * v

    -- Physics
    v <- integral <<< iPre 0 -< clampAcc v ad
    x <- (x0 +) ^<< integral -< v

  let fire = leftButtonPress gi
  returnA -< SimpleGunState
    { sgsPos = V2 x y0
    , sgsVel = V2 v 0
    , sgsFired = fire `tag` ()
    }

clampAcc :: (Num a, Ord a) => a -> a -> a
clampAcc v ad =
  let a = symLimit gunAccMax ad
   in if (-gunSpeedMax) <= v && v <= gunSpeedMax
         || v < (-gunSpeedMax) && a > 0
         || v > gunSpeedMax && a < 0
     then a
     else 0
  where
    limit ll ul x = max ll (min ul x)
    symLimit l = limit (-abs l) (abs l)
