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
import SimpleGun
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
import Data.List ((\\))
import Data.Foldable
import GHC.Stack
import System.IO
import Linear
import Control.Monad.Zip

data AppState = AppState
  { _windowSize :: DisplayRegion
  , _gameState :: SimpleGunState
  }

data Name = GameScreen deriving (Eq, Ord, Show)

makeLenses ''AppState

withGameUI :: HasCallStack => AppThread -> SimpleGunState -> (BrickThread () SimpleGunState GameInput -> IO a) -> IO a
withGameUI th sgs0 k = do
  _windowSize <- appThreadVty th >>= displayBounds . outputIface
  let s0 = AppState
        { _gameState = sgs0
        , _windowSize
        }
  withBrickThread th theapp s0 (k . mapBrickResult (const ()))

theapp :: TChan GameInput -> App AppState SimpleGunState Name
theapp c = App
  { appAttrMap = const globalStyle
  , appStartEvent = pure ()
  , appChooseCursor = neverShowCursor
  , ..
  }
  where
    appDraw s = [ clickable GameScreen $ drawSimpleGunState (s ^. gameState) ]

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

    appHandleEvent _ = pure ()

drawSimpleGunState :: SimpleGunState -> Widget n
drawSimpleGunState sgs =
  Widget
    { hSize = Greedy
    , vSize = Greedy
    , render = do
        ctx <- ask
        let height = ctx ^. availHeightL
            width = ctx ^. availWidthL
            attrmap = ctx ^. ctxAttrMapL
        pure $ emptyResult { image = gameStateImage sgs attrmap (width, height) }
    }

gameStateImage :: SimpleGunState -> AttrMap -> DisplayRegion -> Image
gameStateImage SimpleGunState{sgsPos} attrmap dr@(width, height) = displayedSimState
  where
    emptyCell = translateX 1 $ text' defAttr mempty
    occupiedCell attr = text' (attrMapLookup attr attrmap) "█"

    cells :: Vector (Vector Image)
    cells = runST $ do
      matrix <- MV.replicate (height * width) emptyCell

      -- rasterised circle around sgsPos
      let Location (uncurry V2 -> sgsCentreCell) = gamePositionToScreen dr sgsPos
          gunRadius = 0.1 :: Double
          V2 gunCellsRadiusX gunCellsRadiusY =
            let Location (uncurry V2 -> x) = gamePositionToScreen dr $ sgsPos + V2 gunRadius gunRadius
             in 1 + abs (x - sgsCentreCell)
          possibleGunCells =
            [ c | x <- [-gunCellsRadiusX..gunCellsRadiusX]
            , y <- [-gunCellsRadiusY..gunCellsRadiusY]
            , let c = sgsCentreCell + V2 x y
            , and $ mzipWith (<) c (V2 width height)
            , and $ mzipWith (<=) 0 c
            ]
          gunCells = filter (\(V2 x y) -> (\p -> qd p sgsPos <= gunRadius ^ (2 :: Int)) . screenToGamePosition dr $ Location (x,y)) possibleGunCells

      forM_ gunCells \(V2 col row) ->
        MV.write matrix (row * width + col) (occupiedCell gunAttr)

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
