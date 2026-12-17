{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE OrPatterns #-}
module App.UI.GameScreen (withGameUI) where

import App.Thread
import Graphics.Vty
import Brick
import Control.Lens
import Control.Concurrent.STM
import App.UI.Style
import Control.Monad.IO.Class
import FRP.Yampa
import Linear.V2
import Data.Vector (Vector)
import Control.Monad.Reader
import qualified Data.Vector as V
import Control.Monad.ST
import qualified Data.Vector.Mutable as MV
import Data.Foldable
import GHC.Stack
import Control.Monad.Zip
import Control.Monad
import SpaceInvaders
import Linear.Metric (qd)

data AppState = AppState
  { _windowSize :: DisplayRegion
  , _gameState :: (Int, [ObsObjState])
  }

data Name = GameScreen deriving (Eq, Ord, Show)

makeLenses ''AppState

withGameUI :: HasCallStack => AppThread -> (Int, [ObsObjState]) -> (BrickThread () (Int, [ObsObjState]) GameInput -> IO a) -> IO a
withGameUI th sgs0 k = do
  _windowSize <- appThreadVty th >>= displayBounds . outputIface
  let s0 = AppState
        { _gameState = sgs0
        , _windowSize
        }
  withBrickThread th theapp s0 (k . mapBrickResult (const ()))

theapp :: TChan GameInput -> App AppState (Int, [ObsObjState]) Name
theapp c = App
  { appAttrMap = const globalStyle
  , appStartEvent = pure ()
  , appChooseCursor = neverShowCursor
  , ..
  }
  where
    appDraw s = [ str ("Score: " ++ show (s ^. gameState . _1)) Brick.<=> clickable GameScreen (drawGameObjects (s ^. gameState . _2)) ]

    -- game state update
    appHandleEvent (AppEvent sgs) = gameState .= sgs

    -- exit events
    appHandleEvent (VtyEvent (EvKey (KChar 'c') [MCtrl])) = halt
    appHandleEvent (VtyEvent (EvKey KEsc _)) = halt

    -- window resize
    appHandleEvent (VtyEvent (EvResize w h)) = windowSize .= (w,h)

    appHandleEvent (MouseDown GameScreen b@(BLeft; BRight) _ l) = do
      dr <- lookupExtent GameScreen >>= maybe (use windowSize) \(Extent _ _ dr) -> pure dr
      let pos = screenToGamePosition dr l
          gi = case b of
            BLeft -> mempty{leftButtonPress = Event pos}
            BRight -> mempty{rightButtonPress = Event pos}
      liftIO . atomically $ writeTChan c gi
      continueWithoutRedraw

    appHandleEvent _ = continueWithoutRedraw

drawGameObjects :: [ObsObjState] -> Widget n
drawGameObjects oos =
  Widget
    { hSize = Greedy
    , vSize = Greedy
    , render = do
        ctx <- ask
        let height = ctx ^. availHeightL
            width = ctx ^. availWidthL
            attrmap = ctx ^. ctxAttrMapL
        pure $ emptyResult { image = gameObjectsImage oos attrmap (width, height) }
    }

-- | Given 3 vertices of a triangle, return the rasterised triangle.
triangle :: V2 Int -> V2 Int -> V2 Int -> [V2 Int]
-- via bounding box algorithm for triangles
-- https://haqr.eu/tinyrenderer/rasterization/
triangle a b c = do
  let z = coeff a b c
  x <- [bboxMin ^. _x .. bboxMax ^. _x]
  y <- [bboxMin ^. _y .. bboxMax ^. _y]
  let ca = z * coeff (V2 x y) b c
      cb = z * coeff (V2 x y) c a
      cc = z * coeff (V2 x y) a b
  guard $ ca >= 0 && cb >= 0 && cc >= 0
  pure (V2 x y)
  where
    bboxMin = mzipWith min a $ mzipWith min b c
    bboxMax = mzipWith max a $ mzipWith max b c
    -- | signed triangle area * 2
    coeff (V2 ax ay) (V2 bx by) (V2 cx cy) =
      (by-ay)*(bx+ax) + (cy-by)*(cx+bx) + (ay - cy) * (ax + cx)

-- | Rasterised circle with a centre.
circle :: DisplayRegion -> Position2 -> Length -> [V2 Int]
-- TODO needs a less naive algorithm
-- or alternatively could make everything a triangle
circle dr@(width, height) o r =
  let Location (uncurry V2 -> o') = gamePositionToScreen dr o
      V2 rx ry =
        let Location (uncurry V2 -> x) = gamePositionToScreen dr $ o + V2 r r
         in 1 + abs (x - o')
      possibleCells = [ o' + V2 x y | x <- [-rx..rx], y <- [-ry, ry]]
      circleCells =
        o' : filter (\(V2 x y) -> (\p -> qd p o <= r ^ (2 :: Int)) $ screenToGamePosition dr (Location (x,y))) possibleCells
      truncatedCircleCells =
        [ c | c <- circleCells
            , and $ mzipWith (<) c (V2 width height)
            , and $ mzipWith (<=) 0 c]
   in truncatedCircleCells

gameObjectsImage :: [ObsObjState] -> AttrMap -> DisplayRegion -> Image
gameObjectsImage oos attrmap dr@(width, height) = displayedSimState
  where
    emptyCell = translateX 1 $ text' defAttr mempty
    occupiedCell attr = text' (attrMapLookup attr attrmap) "█"

    cells :: Vector (Vector Image)
    cells = runST $ do
      matrix <- MV.replicate (height * width) emptyCell

      forM_ oos \case
        OOSGun{oosPos, oosRadius} -> do
          -- triangle with peak at sgsPos
          let (Location (uncurry V2 -> a)) = gamePositionToScreen dr (oosPos + V2 0 oosRadius)
              (Location (uncurry V2 -> b)) = gamePositionToScreen dr (oosPos - V2 oosRadius oosRadius)
              (Location (uncurry V2 -> c)) = gamePositionToScreen dr (oosPos - V2 (-oosRadius) oosRadius)
              gunCells =
                [ z | z <- triangle a b c
                , and $ mzipWith (<) z (V2 width height)
                , and $ mzipWith (<=) 0 z
                ]

          forM_ gunCells \(V2 col row) ->
            MV.write matrix (row * width + col) (occupiedCell gunAttr)
        OOSAlien{oosPos, oosRadius} -> do
          forM_ (circle dr oosPos oosRadius) \(V2 col row) ->
            MV.write matrix (row * width + col) (occupiedCell alienAttr)
        OOSMissile{oosPos, oosRadius} -> do
          forM_ (circle dr oosPos oosRadius) \(V2 col row) ->
            MV.write matrix (row * width + col) (occupiedCell missileAttr)

      matrix' <- V.unsafeFreeze matrix
      pure $ V.map (\row -> V.slice (row * width) width matrix') (V.generate height id)

    -- TODO I forgot why I preferred V.foldr' over V.foldl'

    lineImages :: Vector Image
    lineImages = V.map (V.foldr' horizJoin mempty) cells

    displayedSimState = V.foldr' vertJoin mempty lineImages


-- | > gamePositionToScreen . screenToGamePosition = id
--
-- >>> gamePositionToScreen (100, 100) (V2 0.1 0.355)
-- Location {loc = (10,64)}
gamePositionToScreen :: DisplayRegion -> Position2 -> Location
-- | > gamePositionToScreen . screenToGamePosition = id
--
-- Returns the centre of the given screen cell.
--
-- >>> screenToGamePosition (100, 100) (Location (10,10))
-- V2 0.1 0.9
screenToGamePosition :: DisplayRegion -> Location -> Position2

-- game coordinates go from 0 to 1 in both directions
gamePositionToScreen (width, height) (V2 x ((1 -) -> y))
  | width <= 2*height =
    let topOffset = height - (width `div` 2)
    -- excess height is at the top of the screen
     in Location (floor $ fromIntegral width * x, topOffset + floor (fromIntegral width * (y / 2)))
  | otherwise =
    let leftOffset = (width `div` 2) - height
    -- excess width is at both sides of the screen
     in Location (leftOffset + floor (fromIntegral height * (2*x)), floor $ fromIntegral height * y)

screenToGamePosition (width, height) (Location (x,y))
  | width <= 2*height =
    let topOffset = height - (width `div` 2)
        y' = y - topOffset
        w = fromIntegral width
        cellMidpoint = V2 (1 / (2*w)) (1 / w)
     in cellMidpoint + V2 (fromIntegral x / w) (1 - 2*(fromIntegral y' / w))
  | otherwise =
    let leftOffset = (width `div` 2) - height
        x' = x - leftOffset
        h = fromIntegral height
        cellMidpoint = V2 (1 / (4*h)) (1 / (2*h))
     in cellMidpoint + V2 (fromIntegral x' / (2*h)) (1 - (fromIntegral y / h))
