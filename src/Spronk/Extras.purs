-- | Things that stick out of the head.
-- |
-- | Ears, horns and shapes the user draws are flat cut-outs standing in the
-- | plane that runs through the middle of the head from side to side. The
-- | renderer turns that whole plane with the head, like a card spun on a
-- | stick. Headphones and the visor wrap around the head instead, so they
-- | work out their own position for each turn angle.
module Spronk.Extras
  ( Extra(..)
  , Layers
  , allExtras
  , extraName
  , defaultExtraPaint
  , extraTop
  , extra
  , extraThumb
  , Bounds
  , shapePad
  , mirrored
  , shapesD
  , shapes
  , shapesBounds
  , customThumb
  ) where

import Prelude

import Data.Array (concatMap, drop, foldl, head, length, range)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Number (abs, cos, pi, round, sin)
import Data.String (joinWith)
import Spronk.Geometry (Pt, cx, headR, headY, viewW)
import Spronk.Parts (Paint(..), Tones, ink, outline)
import Spronk.Svg (Attr, Svg, el, n, (=:))

data Extra = BunnyEars | CatEars | Horns | Headphones | Visor

derive instance Eq Extra

allExtras :: Array Extra
allExtras = [ BunnyEars, CatEars, Horns, Headphones, Visor ]

extraName :: Extra -> String
extraName = case _ of
  BunnyEars -> "Bunny ears"
  CatEars -> "Cat ears"
  Horns -> "Horns"
  Headphones -> "Headphones"
  Visor -> "Visor"

-- | The paint an extra takes when it is first switched on.
defaultExtraPaint :: Extra -> Paint
defaultExtraPaint = case _ of
  BunnyEars -> Slot1
  CatEars -> Slot1
  Horns -> Slot1
  Headphones -> Slot2
  Visor -> Slot2

-- | How far an extra reaches above the top of the head, as a negative
-- | number. The frame grows by this much so that tall extras are not cut off.
extraTop :: Extra -> Number
extraTop = case _ of
  BunnyEars -> -100.0
  CatEars -> -24.0
  Horns -> -44.0
  Headphones -> -16.0
  Visor -> 0.0

-- | `flat` holds cut-outs in the plane through the middle of the head, drawn
-- | as they look from the front. `back` and `front` hold parts that are
-- | already placed for the current turn angle, behind and over the head.
type Layers = { flat :: Array Svg, back :: Array Svg, front :: Array Svg }

type Sides = { back :: Array Svg, front :: Array Svg }

wrapped :: Sides -> Layers
wrapped { back, front } = { flat: [], back, front }

fill :: String -> Attr
fill c = "fill" =: c

path :: String -> Array Attr -> Svg
path d as = el "path" ([ "d" =: d ] <> as) []

deg :: Number -> Number
deg d = d * pi / 180.0

-- | The same cut-out on both sides of the head. `lat` is how far down from
-- | the top its root sits, as a negative latitude in radians. The shape is
-- | drawn around its root at the origin, pointing up, with its inner edge
-- | towards negative x. It leans away from the middle of the head by `lean`
-- | degrees and is mirrored on the left. Its outline is left open along the
-- | bottom so that it joins the head without a line across the root.
pair :: { lat :: Number, lean :: Number } -> Array Svg -> Array Svg
pair { lat, lean } shape = [ seat (-1.0), seat 1.0 ]
  where
  seat side =
    el "g"
      [ "transform" =:
          ( "translate(" <> n (cx + side * headR * cos lat) <> " " <> n (headY + headR * sin lat) <> ")"
              <> " rotate(" <> n (side * lean) <> ")"
              <> " scale(" <> n side <> " 1)"
          )
      ]
      shape

-- | One ear cup and the half of the headband that runs from the top of the
-- | head down to it.
headphoneSide :: Number -> Tones -> Number -> Sides
headphoneSide rot { main, accent } lon =
  if z >= -0.05 then { back: [], front: parts } else { back: parts, front: [] }
  where
  a = lon + rot
  s = sin a
  z = cos a
  bandR = headR + 7.0
  x = cx + bandR * s
  w = 22.0 + 40.0 * (1.0 - abs s)
  parts =
    [ path
        ( "M" <> n cx <> " " <> n (headY - bandR)
            <> "A" <> n (abs (x - cx)) <> " " <> n bandR <> " 0 0 "
            <> (if s < 0.0 then "0" else "1")
            <> " " <> n x <> " " <> n headY
        )
        [ fill "none"
        , "stroke" =: outline
        , "stroke-width" =: "11"
        , "stroke-linecap" =: "round"
        ]
    , el "rect"
        ( [ "x" =: n (x - w / 2.0)
          , "y" =: n (headY - 34.0)
          , "width" =: n w
          , "height" =: "68"
          , "rx" =: n (if w / 2.0 < 16.0 then w / 2.0 else 16.0)
          , fill main
          ]
            <> ink
        )
        []
    , el "rect"
        [ "x" =: n (x - w / 4.0)
        , "y" =: n (headY - 18.0)
        , "width" =: n (w / 2.0)
        , "height" =: "36"
        , "rx" =: n (w / 4.0)
        , fill accent
        ]
        []
    ]

-- | A band on a slightly larger sphere than the head, between two longitudes
-- | and two latitudes. The part that has turned past the edge of the head is
-- | cut off. An empty string means none of it faces the viewer.
bandPoints :: Number -> Number -> { lon0 :: Number, lon1 :: Number, lat0 :: Number, lat1 :: Number } -> String
bandPoints rot scale { lon0, lon1, lat0, lat1 } =
  if hi - lo < 0.03 then ""
  else joinWith " " (map (corner lat0) steps <> map (corner lat1 <<< (steps' - _)) steps)
  where
  turn = rot - 2.0 * pi * round (rot / (2.0 * pi))
  clampA v = if v < -pi / 2.0 then -pi / 2.0 else if v > pi / 2.0 then pi / 2.0 else v
  lo = clampA (lon0 + turn)
  hi = clampA (lon1 + turn)
  steps' = 14
  steps = range 0 steps'
  r = headR * scale
  corner lat i =
    let
      a = lo + (hi - lo) * toNumber i / toNumber steps'
    in
      n (cx + r * cos lat * sin a) <> "," <> n (headY + r * sin lat)

visor :: Number -> Tones -> Sides
visor rot { main, accent } = { back: [], front: glass <> glint }
  where
  shape = { lon0: deg (-80.0), lon1: deg 80.0, lat0: -0.42, lat1: 0.2 }
  glass = case bandPoints rot 1.06 shape of
    "" -> []
    pts -> [ el "polygon" ([ "points" =: pts, fill main ] <> ink) [] ]
  glint = case bandPoints rot 1.06 { lon0: deg (-58.0), lon1: deg (-14.0), lat0: -0.3, lat1: -0.16 } of
    "" -> []
    pts ->
      [ el "polygon"
          [ "points" =: pts
          , fill accent
          , "fill-opacity" =: "0.75"
          , "stroke" =: accent
          , "stroke-width" =: "6"
          , "stroke-linejoin" =: "round"
          , "stroke-opacity" =: "0.75"
          ]
          []
      ]

-- | The extra for a turn angle and its colours.
extra :: Number -> Tones -> Extra -> Layers
extra rot tones@{ main, accent } = case _ of
  BunnyEars -> cutOut $ pair { lat: deg (-52.0), lean: 14.0 }
    [ path "M-19 24C-32 -44 -23 -118 0 -120C23 -118 32 -44 19 24" ([ fill main ] <> ink)
    , path "M-8 4C-15 -42 -11 -92 0 -94C11 -92 15 -42 8 4Z" [ fill accent ]
    ]
  CatEars -> cutOut $ pair { lat: deg (-48.0), lean: 12.0 }
    [ path "M-34 26L2 -50L34 26" ([ fill main ] <> ink)
    , path "M-14 14L1 -22L15 14Z" [ fill accent ]
    ]
  Horns -> cutOut $ pair { lat: deg (-58.0), lean: 10.0 }
    [ path "M-18 22C-10 -6 -18 -34 -30 -58C0 -46 22 -18 20 22" ([ fill main ] <> ink) ]
  Headphones -> wrapped (headphoneSide rot tones (deg (-90.0)) <> headphoneSide rot tones (deg 90.0))
  Visor -> wrapped (visor rot tones)
  where
  cutOut flat = { flat, back: [], front: [] }

dome :: Svg
dome = el "circle"
  ([ "cx" =: n cx, "cy" =: n headY, "r" =: n headR, fill "#f4f1de" ] <> ink)
  []

extraThumb :: Extra -> Svg
extraThumb e =
  el "svg" [ "viewBox" =: "30 -20 340 345", "class" =: "thumb-svg" ]
    (layers.flat <> layers.back <> [ dome ] <> layers.front)
  where
  tones = case e of
    Headphones -> { main: "#4a4e69", accent: "#ff9f1c" }
    Visor -> { main: "#23233a", accent: "#7df9ff" }
    _ -> { main: "#f4f1de", accent: "#ffb3cf" }
  layers = extra 0.0 tones e

-- Shapes of your own --------------------------------------------------------

-- | The drawing area for your own shapes, in figure units. It shows the head
-- | from the front with room around it.
shapePad :: { x :: Number, y :: Number, w :: Number, h :: Number }
shapePad = { x: cx - 240.0, y: headY - 250.0, w: 480.0, h: 400.0 }

-- | An outline flipped across the centre line of the head.
mirrored :: Array Pt -> Array Pt
mirrored = map \p -> p { x = 2.0 * cx - p.x }

-- | Every outline to draw: the ones the user drew, and their mirror images
-- | when mirroring is on.
withMirrors :: Boolean -> Array (Array Pt) -> Array (Array Pt)
withMirrors mirror outlines = if mirror then outlines <> map mirrored outlines else outlines

closedD :: Array Pt -> String
closedD pts =
  if length pts < 3 then ""
  else "M" <> joinWith "L" (map (\p -> n p.x <> " " <> n p.y) pts) <> "Z"

-- | Closed path data for all outlines, for the drawing pad.
shapesD :: Boolean -> Array (Array Pt) -> String
shapesD mirror outlines = joinWith "" (map closedD (withMirrors mirror outlines))

-- | Path data for the visible edge of an outline. Edges that lie wholly
-- | inside the head are left out, so the shape joins the head without a line
-- | across its root. With mirroring on, edges along the centre line are left
-- | out too, so a shape that touches the centre joins its mirror image.
edgeD :: Boolean -> Array Pt -> String
edgeD mirror pts = case head pts of
  Nothing -> ""
  Just first -> (foldl step { out: "", prev: first, down: false } (drop 1 pts <> [ first ])).out
  where
  xy p = n p.x <> " " <> n p.y
  inside p = (p.x - cx) * (p.x - cx) + (p.y - headY) * (p.y - headY) < headR * headR
  onCentre p = mirror && abs (p.x - cx) < 0.6
  hidden p q = (inside p && inside q) || (onCentre p && onCentre q)
  step acc p =
    if hidden acc.prev p then acc { prev = p, down = false }
    else
      { out: acc.out <> (if acc.down then "" else "M" <> xy acc.prev) <> "L" <> xy p
      , prev: p
      , down: true
      }

-- | The user's outlines as cut-outs in one colour.
shapes :: String -> Boolean -> Array (Array Pt) -> Array Svg
shapes color mirror outlines = concatMap draw (withMirrors mirror outlines)
  where
  draw pts = case closedD pts of
    "" -> []
    d ->
      [ path d [ fill color ]
      , path (edgeD mirror pts) ([ fill "none" ] <> ink)
      ]

type Bounds = { minX :: Number, maxX :: Number, minY :: Number }

-- | How far the user's outlines reach. No outlines gives the bounds of the
-- | plain frame.
shapesBounds :: Boolean -> Array (Array Pt) -> Bounds
shapesBounds mirror outlines =
  foldl grow { minX: 0.0, maxX: viewW, minY: 0.0 } (join (withMirrors mirror outlines))
  where
  grow b p = { minX: min b.minX p.x, maxX: max b.maxX p.x, minY: min b.minY p.y }

customThumb :: Svg
customThumb =
  el "svg" [ "viewBox" =: "30 -20 340 345", "class" =: "thumb-svg" ]
    ( shapes "#ffd23f" true
        [ [ { x: 250.0, y: 110.0 }, { x: 262.0, y: 40.0 }, { x: 300.0, y: 20.0 }, { x: 290.0, y: 70.0 }, { x: 300.0, y: 130.0 } ]
        , [ { x: 300.0, y: 170.0 }, { x: 365.0, y: 150.0 }, { x: 350.0, y: 190.0 }, { x: 365.0, y: 225.0 }, { x: 300.0, y: 215.0 } ]
        ]
        <> [ dome ]
    )
