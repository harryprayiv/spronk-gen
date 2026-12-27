-- | The figure is a sphere (head) on a truncated cone (body), seen straight on
-- | with an orthographic camera. Drawn points are stored in surface
-- | coordinates, so turning the figure carries the drawing around the shape.
module Spronk.Geometry
  ( Pt
  , SurfPt(..)
  , Layer(..)
  , viewW
  , viewH
  , cx
  , headY
  , headR
  , bodyTop
  , bodyBot
  , rTop
  , rBot
  , bodyR
  , unproject
  , project
  , strokeD
  ) where

import Prelude

import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Data.Number (abs, asin, atan2, cos, sin, sqrt)
import Spronk.Svg (n)

type Pt = { x :: Number, y :: Number }

data SurfPt
  = OnHead { lon :: Number, lat :: Number }
  | OnBody { ang :: Number, t :: Number }

data Layer = HeadLayer | BodyLayer

derive instance Eq Layer

viewW :: Number
viewW = 400.0

viewH :: Number
viewH = 560.0

cx :: Number
cx = 200.0

headY :: Number
headY = 185.0

headR :: Number
headR = 115.0

bodyTop :: Number
bodyTop = 262.0

bodyBot :: Number
bodyBot = 522.0

rTop :: Number
rTop = 50.0

rBot :: Number
rBot = 92.0

-- | The radius of the body at height `t`, from 0 at the neck to 1 at the base.
bodyR :: Number -> Number
bodyR t = rTop + (rBot - rTop) * t

-- | Screen point to surface point, given the current turn angle in radians.
-- | The head wins where it overlaps the body. Nothing means the point missed
-- | the figure.
unproject :: Number -> Pt -> Maybe SurfPt
unproject rot p =
  let
    dx = (p.x - cx) / headR
    dy = (p.y - headY) / headR
    d2 = dx * dx + dy * dy
    t = (p.y - bodyTop) / (bodyBot - bodyTop)
    s = (p.x - cx) / bodyR t
  in
    if d2 < 0.96 then
      Just (OnHead { lon: atan2 dx (sqrt (1.0 - d2)) - rot, lat: asin dy })
    else if t > 0.0 && t < 1.0 && abs s < 0.98 then
      Just (OnBody { ang: asin s - rot, t })
    else Nothing

-- | Surface point to screen point. Nothing means the point is on the far side.
project :: Number -> SurfPt -> Maybe Pt
project rot = case _ of
  OnHead { lon, lat } ->
    let
      a = lon + rot
    in
      if cos a > 0.0 then
        Just { x: cx + headR * cos lat * sin a, y: headY + headR * sin lat }
      else Nothing
  OnBody { ang, t } ->
    let
      a = ang + rot
    in
      if cos a > 0.0 then
        Just { x: cx + bodyR t * sin a, y: bodyTop + t * (bodyBot - bodyTop) }
      else Nothing

layerOf :: SurfPt -> Layer
layerOf = case _ of
  OnHead _ -> HeadLayer
  OnBody _ -> BodyLayer

-- | SVG path data for the part of a stroke that belongs to one layer and
-- | faces the viewer. A segment is drawn when either of its ends is on the
-- | layer, so a line that crosses from head to body has no gap at the neck;
-- | the caller clips each layer to its own shape. The pen lifts wherever the
-- | stroke goes around the back or missed the figure. Every pen-down starts
-- | with a zero length segment so a single tap still shows as a dot.
strokeD :: Number -> Layer -> Array (Maybe SurfPt) -> String
strokeD rot layer pts = (foldl step { out: "", prev: Nothing, down: false } pts).out
  where
  visible sp = project rot sp <#> \p -> { p, on: layerOf sp == layer }
  xy p = n p.x <> " " <> n p.y
  move p = "M" <> xy p <> "h0"
  step acc mp = case mp >>= visible of
    Nothing -> acc { prev = Nothing, down = false }
    Just cur -> case acc.prev of
      Just pr | pr.on || cur.on ->
        { out: acc.out <> (if acc.down then "" else move pr.p) <> "L" <> xy cur.p
        , prev: Just cur
        , down: true
        }
      _ ->
        if cur.on then { out: acc.out <> move cur.p, prev: Just cur, down: true }
        else acc { prev = Just cur, down = false }
