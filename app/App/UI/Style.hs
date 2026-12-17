module App.UI.Style
  ( globalStyle

  , buttonAttr
  , selectedAttr
  , unselectableAttr

  , gunAttr
  , alienAttr
  , missileAttr
  ) where

import Brick.AttrMap
import Graphics.Vty.Attributes
import Brick.Util (style)

buttonAttr :: AttrName
buttonAttr = attrName "button"

selectedAttr :: AttrName
selectedAttr = attrName "selected"

unselectableAttr :: AttrName
unselectableAttr = attrName "unselectable"

gunAttr :: AttrName
gunAttr = attrName "Gun"
alienAttr :: AttrName
alienAttr = attrName "Alien"
missileAttr :: AttrName
missileAttr = attrName "Missile"

globalStyle :: AttrMap
globalStyle = attrMap defAttr
  [ (buttonAttr <> selectedAttr, style standout)
  , (buttonAttr <> unselectableAttr, style dim)
  , (buttonAttr <> selectedAttr <> unselectableAttr, style dim `withStyle` standout)
  , (gunAttr, withForeColor defAttr red)
  , (alienAttr, withForeColor defAttr green)
  , (missileAttr, withForeColor defAttr yellow)
  ]
