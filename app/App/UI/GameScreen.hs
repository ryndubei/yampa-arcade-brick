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

data AppState = AppState
  { _windowSize :: DisplayRegion
  , _gameState :: SimpleGunState
  }

data Name = GameScreen deriving (Eq, Ord)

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
    appDraw s = [ reportExtent GameScreen $ drawSimpleGunState (s ^. gameState) ]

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
          -- gun is 0.05 of the game window size
          gunRadius = floor ((0.1 :: Double) * fromIntegral (min width height)) + 1
          possibleGunCells = [ sgsCentreCell + V2 x y | x <- [-gunRadius..gunRadius] \\ [0], y <- [-gunRadius..gunRadius] \\ [0] ]
          gunCells =
            sgsCentreCell : filter (\(V2 x y) -> (\p -> abs (sgsPos - p) <= 0.1) . screenToGamePosition dr $ Location (x,y)) possibleGunCells

      forM_ gunCells \(V2 col row) ->
        MV.write matrix (row * width + col) (occupiedCell gunAttr)

      matrix' <- V.unsafeFreeze matrix
      pure $ V.map (\row -> V.slice (row * width) width matrix') (V.generate height id)

    -- TODO I forgot why I preferred V.foldr' over V.foldl'

    lineImages :: Vector Image
    lineImages = V.map (V.foldr' horizJoin mempty) cells

    displayedSimState = V.foldr' vertJoin mempty lineImages


-- | > gamePositionToScreen . screenToGamePosition = id
gamePositionToScreen :: DisplayRegion -> Position2 -> Location
-- | > gamePositionToScreen . screenToGamePosition = id
--
-- Returns the centre of the given screen cell.
screenToGamePosition :: DisplayRegion -> Location -> Position2

-- game coordinates go from 0 to 1 in both directions
gamePositionToScreen (width, height) (V2 x ((1 -) -> y))
  | width <= height =
    -- excess height is at the top of the screen
    Location (floor $ fromIntegral width * x, topOffset + floor (fromIntegral width * y))
  | otherwise =
    -- excess width is at both sides of the screen
    Location (leftOffset + floor (fromIntegral height * x) , floor $ fromIntegral height * y)
  where
    topOffset = height - width
    leftOffset = (width - height) `div` 2

screenToGamePosition (width, height) (Location (x,y))
  | width <= height =
    let y' = y - topOffset
        w = fromIntegral width
     in V2 (fromIntegral x / w) (1 - (fromIntegral y' / w))
  | otherwise =
    let x' = x - leftOffset
        h = fromIntegral height
     in 0.5 + V2 (fromIntegral x' / h) (1 - (fromIntegral y / h))
  where
    topOffset = height - width
    leftOffset = (width - height) `div` 2
