{-# LANGUAGE Arrows #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE MultiWayIf #-}
{- HLINT ignore "Use lambda-case" -}
module SpaceInvaders
  ( GameInput(..)

  , Length
  , Position2
  , Velocity2
  , Acceleration2
  , Velocity
  , Acceleration
  , Heading

  , Object
  , ObjInput(..)
  , ObjOutput(..)
  , ObsObjState(..)

  , multiRoundGame
  ) where

import Linear
import FRP.Yampa
import Control.Applicative
import Control.Lens
import IdentityList
import System.Random


instance VectorSpace (V2 Double) Double where
  zeroVector = 0
  (*^) = (Linear.*^)
  (^+^) = (Linear.^+^)
  dot = Linear.dot


data GameInput = GameInput
  { leftButtonPress :: !(Event Position2)
  , rightButtonPress :: !(Event Position2)
  } deriving Show

instance Semigroup GameInput where
  gi1 <> gi2 = GameInput
    -- latest events take priority
    { leftButtonPress = leftButtonPress gi2 <|> leftButtonPress gi1
    , rightButtonPress = rightButtonPress gi2 <|> rightButtonPress gi1
    }

instance Monoid GameInput where
  mempty = GameInput NoEvent NoEvent


type Length = Double
type Position2 = V2 Double
type Velocity2 = V2 Double
type Acceleration2 = V2 Double
type Velocity = Double
type Acceleration = Double
type Heading = Double


type Object = SF ObjInput ObjOutput

data ObjInput = ObjInput
  { oiHit :: !(Event ())
  , oiGameInput :: !GameInput
  } deriving Show

data ObjOutput = ObjOutput
  { ooObsObjState :: !ObsObjState
  , ooKillReq :: !(Event ())
  , ooSpawnReq :: !(Event [Object])
  }


data ObsObjState
  = OOSGun
    { oosPos      :: !Position2
    , oosVel      :: !Velocity2
    , oosRadius   :: !Length
    , oosMagazine :: !Int
    }
  | OOSMissile
    { oosPos      :: !Position2
    , oosVel      :: !Velocity2
    , oosRadius   :: !Length
    }
  | OOSAlien
    { oosPos      :: !Position2
    , oosHdng     :: !Heading
    , oosVel      :: !Velocity2
    , oosRadius   :: !Length
    }
  deriving Show


gunRadius :: Length
gunRadius = 0.05

gunAccMax :: Acceleration
gunAccMax = 2

gunSpeedMax :: Velocity
gunSpeedMax = 1

missileInitialSpeed :: Velocity
missileInitialSpeed = 1

-- >>> map (oosPos . ooObsObjState) $ embed (gun (V2 0 0)) (ObjInput NoEvent mempty, [(0.1, Just (ObjInput {oiHit = NoEvent, oiGameInput = (mempty { rightButtonPress = Event 0.5 })})), (0.3, Just (ObjInput NoEvent mempty))])
-- [V2 0.0 0.0,V2 0.0 0.0,V2 0.18 0.0]
gun :: Position2 -> Object
gun (V2 x0 y0) = proc oi -> do
  let gi = oiGameInput oi
  (V2 xd _) <- hold (V2 x0 y0) <<< arr (fmap (_x %~ min 1 . max 0) . rightButtonPress) -< gi
  rec
    -- Controller
    let ad = 10 * (xd - x) - 5 * v

    -- Physics
    v <- integral <<< iPre 0 -< clampAcc v ad
    x <- (x0 +) ^<< integral -< v

  let trigger = leftButtonPress gi
  (level, fire) <- magazine 20 0.5 -< trigger `tag` ()
  returnA -< ObjOutput
    { ooObsObjState = OOSGun (V2 x y0) (V2 v 0) gunRadius level
    , ooKillReq = noEvent
    , ooSpawnReq = fire `tag` [missile (V2 x (y0 + gunRadius)) (V2 v missileInitialSpeed)]
    }

clampAcc :: Velocity -> Acceleration -> Acceleration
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


alienAccMax :: Acceleration
alienAccMax = 1

alienRadius :: Length
alienRadius = 0.05

alienShieldMax :: Double
alienShieldMax = 1

alienShieldRecharge :: Double
alienShieldRecharge = 0.1

missileShieldDamage :: Double
missileShieldDamage = 0.5

-- >>> newStdGen >>= \g -> pure $ map ooObsObjState $ embed (alien g 0.5 (-0.5)) (ObjInput NoEvent mempty, [])
alien :: RandomGen g => g -> Position2 -> Velocity -> Object
alien g p0 vyd = proc oi -> do
  -- Pick a desired horizontal position
  rx <- noiseR (0 :: Double, 1) g -< ()
  smpl <- occasionally g 5 () -< ()
  xd <- hold (p0 ^. _x) -< smpl `tag` rx

  rec
    -- Controller
    let axd = 5 * (xd - p ^. _x) - 3 * (v ^. _x)
        ayd = 20 * (vyd - v ^. _y)
        ad = V2 axd ayd
        -- If current heading would be NaN due to zero acceleration, use the
        -- previous heading.
        h = unangle ad & \h1 -> if isNaN h1 then hp else h1
    adp <- iPre ad0 -< ad
    hp <- iPre h0 -< h

    -- Physics
    let a = min alienAccMax (Linear.norm adp) Linear.*^ angle hp
    vp <- iPre v0 -< v
    pp <- iPre p0 -< p
    ffi <- forceField -< (pp, vp)
    v <- (v0 +) ^<< impulseIntegral -< (gravity + a, ffi)
    p <- (p0 +) ^<< integral -< v

  -- Shields
  sl <- shield -< oiHit oi
  die <- edge -< sl <= 0

  returnA -< ObjOutput
    { ooObsObjState = OOSAlien p h v alienRadius
    , ooKillReq = die
    , ooSpawnReq = noEvent
    }
  where
    v0 = zeroVector
    h0 = if vyd <= 0 then 3 * pi / 2 else pi / 2
    ad0 = V2 0 (20 * vyd)

gravity :: Acceleration2
gravity = V2 0 (-0.5)

shield :: SF (Event ()) Double
shield = proc hit -> do
  rec
    let recharge = if slp < alienShieldMax then alienShieldRecharge else 0
    sl <- (alienShieldMax +) ^<< impulseIntegral -< (recharge, hit `tag` missileShieldDamage)
    slp <- iPre alienShieldMax -< sl
  returnA -< sl

forceField :: SF (Position2, Velocity2) (Event Velocity2)
forceField = arr \(V2 x _, V2 vx vy) ->
  if | x <= 0 && vx < 0 -> Event (V2 (-vx) vy)
     | x >= 1 && vx > 0 -> Event (V2 (-vx) vy)
     | otherwise -> NoEvent


missileRadius :: Length
missileRadius = 0.025

missileSelfDestruct :: Time
missileSelfDestruct = 2

-- >>> map ooObsObjState $ embed (missile 0.5 1) (ObjInput NoEvent mempty, [])
-- [OOSMissile {oosPos = V2 0.5 0.5, oosVel = V2 1.0 1.0, oosRadius = 2.5e-2}]
missile :: Position2 -> Velocity2 -> Object
missile p0 v0 = proc oi -> do
  rec
    -- Physics
    vp <- iPre v0 -< v
    pp <- iPre p0 -< p
    ffi <- forceField -< (pp, vp)
    v <- (v0 +) ^<< impulseIntegral -< (gravity, ffi)
    p <- (p0 +) ^<< integral -< v

  selfDestruct <- after missileSelfDestruct () -< ()

  let die = oiHit oi <|> selfDestruct
  returnA -< ObjOutput
    { ooObsObjState = OOSMissile p v missileRadius
    , ooKillReq = die
    , ooSpawnReq = noEvent
    }


gameCore :: IL Object -> SF (GameInput, IL ObjOutput) (IL ObjOutput)
gameCore objs = dpSwitch route objs (arr killOrSpawn >>> notYet) (\sfs' f -> gameCore (f sfs'))

route :: (GameInput, IL ObjOutput) -> IL sf -> IL (ObjInput, sf)
route (gi, oos) = mapIL routeAux
  where
    routeAux (k, obj) =
      (ObjInput {oiHit = if k `elem` hs then Event () else NoEvent, oiGameInput = gi}, obj)
    hs = hits (assocsIL (fmap ooObsObjState oos))

hits :: [(ILKey, ObsObjState)] -> [ILKey]
hits = const [] -- TODO

killOrSpawn :: (a, IL ObjOutput) -> Event (IL Object -> IL Object)
killOrSpawn (_, oos) = foldl' (mergeBy (.)) noEvent es
  where
    es :: [Event (IL Object -> IL Object)]
    es = [ mergeBy (.) (ooKillReq oo `tag` deleteIL k) (fmap (foldr (.) id . map insertIL_) (ooSpawnReq oo)) | (k, oo) <- assocsIL oos ]


type Score = Int

game :: SplitGen g => g -> Int -> Velocity -> Score -> SF GameInput ((Int, [ObsObjState]), Event (Either Score Score))
game g nAliens vydAlien score0 = proc gi -> do
  rec
    oos <- gameCore objs0 -< (gi, oos)
  score <- accumHold score0 -< aliensDied oos
  gameOver <- edge -< aliensLanded oos
  newRound <- edge -< noAliensLeft oos
  returnA -< ((score, map ooObsObjState (elemsIL oos)), (newRound `tag` Left score) `lMerge` (gameOver `tag` Right score))
  where
    -- TODO the alien SF does not terminate
    objs0 = listToIL $ [gun (V2 0.5 0.1)] -- ++ aliens
    aliens = zip alienPositions randomGens <&> \(px0, g') -> alien g' (V2 px0 1) vydAlien
    alienPositions = take nAliens [1/(fromIntegral nAliens + 1), 2/(fromIntegral nAliens + 1) ..]
    randomGens = map fst . drop 1 $ iterate (\(_, g') -> splitGen g') (g, g)
    noAliensLeft = not . any (\case OOSAlien{} -> True; _ -> False) . elemsIL . fmap ooObsObjState
    aliensLanded = any (\case OOSAlien{oosPos = V2 _ y} -> y <= 0; _ -> False) . elemsIL . fmap ooObsObjState
    aliensDied =
      (\i -> if i == 0 then NoEvent else Event (i +))
      . length
      . filter (\case
          ObjOutput{ooKillReq = Event (), ooObsObjState = OOSAlien{} } -> True
          _ -> False)
      . elemsIL

multiRoundGame :: SplitGen g => g -> SF GameInput (Int, [ObsObjState])
multiRoundGame g0 = rgAux g0 nAliens0 vydAlien0 0
  where
    nAliens0 = 2
    vydAlien0 = -0.1

    rgAux g nAliens vydAlien score =
      switch (game g' nAliens vydAlien score) \case
        Left score' ->
          rgAux g''
            (nAliens + 1)
            (vydAlien - 0.1)
            score'
        Right _finalScore ->
          rgAux g'' nAliens0 vydAlien0 0
      where
        (g', g'') = splitGen g

magazine :: Int -> Double -> SF (Event ()) (Int, Event ())
magazine n f = proc trigger -> do
  reload <- repeatedly (1/f) () -< ()
  (level, canFire) <- accumHold (n, n > 0) -< (trigger `tag` dec) `lMerge` (reload `tag` inc)
  returnA -< (level, trigger `gate` canFire)
  where
    inc :: (Int, Bool) -> (Int, Bool)
    inc (l, _) | l < n = (l + 1, l > 0)
               | otherwise = (l, l > 0)
    dec :: (Int, Bool) -> (Int, Bool)
    dec (l, _) | l > 0 = (l - 1, True)
               | otherwise = (l, False)
