-- | The part catalogue: colours, eyes, eyelids, mouths and toppers. Every
-- | part is a pure function from colours to SVG. Eyes, eyelids and mouths are
-- | drawn around the face centre at the origin. Toppers are drawn around the
-- | top of the head at the origin.
module Spronk.Parts
  ( Paint(..)
  , Scheme
  , Tones
  , resolve
  , Eyes(..)
  , Lids(..)
  , Mouth(..)
  , Topper(..)
  , allEyes
  , allLids
  , allMouths
  , allToppers
  , defaultEyesPaint
  , defaultLidsPaint
  , defaultMouthPaint
  , defaultTopperPaint
  , palette
  , penColors
  , penWidths
  , outline
  , ink
  , eyes
  , lids
  , mouth
  , topper
  , topperTop
  , eyesThumb
  , lidsThumb
  , mouthThumb
  , topperThumb
  ) where

import Prelude

import Data.Array (range)
import Data.Int (even, toNumber)
import Data.Number (cos, pi, sin, sqrt)
import Data.String (joinWith)
import Spronk.Svg (Attr, Svg, el, n, (=:))

-- Colours ------------------------------------------------------------------

-- | The three colours of a design. `c1` is the body.
type Scheme = { c1 :: String, c2 :: String, c3 :: String }

-- | How one part is coloured: by following a slot of the scheme, or with a
-- | fixed colour of its own. A part that follows a slot changes whenever the
-- | scheme changes.
data Paint = Slot1 | Slot2 | Slot3 | Fixed String

derive instance Eq Paint

resolve :: Scheme -> Paint -> String
resolve scheme = case _ of
  Slot1 -> scheme.c1
  Slot2 -> scheme.c2
  Slot3 -> scheme.c3
  Fixed c -> c

-- | A part's own colour plus a second colour for its details.
type Tones = { main :: String, accent :: String }

palette :: Array String
palette =
  [ "#f25f5c"
  , "#ff9f1c"
  , "#ffd23f"
  , "#8ac926"
  , "#2ec4b6"
  , "#3a86ff"
  , "#7b5cff"
  , "#ff70a6"
  , "#b08968"
  , "#9aa5b1"
  , "#f4f1de"
  , "#4a4e69"
  , "#1d1d2b"
  , "#ffffff"
  ]

penColors :: Array String
penColors =
  [ "#1d1d2b"
  , "#ffffff"
  , "#f25f5c"
  , "#ff9f1c"
  , "#ffd23f"
  , "#58c94a"
  , "#3a86ff"
  , "#7b5cff"
  , "#ff70a6"
  ]

penWidths :: Array Number
penWidths = [ 6.0, 12.0, 22.0 ]

outline :: String
outline = "#1d1d2b"

white :: String
white = "#ffffff"

-- Catalogue ----------------------------------------------------------------

data Eyes = Round | Dots | Tall | Happy | Sleepy | Wink | Starry | OneEye | Specs

derive instance Eq Eyes

data Lids = NoLids | HalfLids | HeavyLids | AngryLids | SadLids

derive instance Eq Lids

data Mouth = Smile | Flat | Oh | Grin | Tongue | Zigzag | NoMouth

derive instance Eq Mouth

data Topper = NoTopper | Crown | PartyHat | Propeller | Sprout | Beanie | Antenna | Bow

derive instance Eq Topper

allEyes :: Array Eyes
allEyes = [ Round, Dots, Tall, Happy, Sleepy, Wink, Starry, OneEye, Specs ]

allLids :: Array Lids
allLids = [ NoLids, HalfLids, HeavyLids, AngryLids, SadLids ]

allMouths :: Array Mouth
allMouths = [ Smile, Flat, Oh, Grin, Tongue, Zigzag, NoMouth ]

allToppers :: Array Topper
allToppers = [ NoTopper, Crown, PartyHat, Propeller, Sprout, Beanie, Antenna, Bow ]

-- | The paint a part takes when it is first chosen.
defaultEyesPaint :: Eyes -> Paint
defaultEyesPaint = case _ of
  Starry -> Slot3
  OneEye -> Slot3
  _ -> Fixed outline

defaultLidsPaint :: Paint
defaultLidsPaint = Slot2

defaultMouthPaint :: Paint
defaultMouthPaint = Fixed outline

defaultTopperPaint :: Paint
defaultTopperPaint = Slot3

-- Drawing helpers ----------------------------------------------------------

-- | The cartoon outline used on every solid shape.
ink :: Array Attr
ink =
  [ "stroke" =: outline
  , "stroke-width" =: "5"
  , "stroke-linejoin" =: "round"
  , "stroke-linecap" =: "round"
  ]

fill :: String -> Attr
fill c = "fill" =: c

-- | An open line with no fill.
pen :: String -> Number -> Array Attr
pen c w =
  [ fill "none"
  , "stroke" =: c
  , "stroke-width" =: n w
  , "stroke-linejoin" =: "round"
  , "stroke-linecap" =: "round"
  ]

-- | A solid shape outlined in a chosen colour.
edged :: String -> String -> Array Attr
edged c line =
  [ fill c
  , "stroke" =: line
  , "stroke-width" =: "5"
  , "stroke-linejoin" =: "round"
  , "stroke-linecap" =: "round"
  ]

circle :: Number -> Number -> Number -> Array Attr -> Svg
circle x y r as = el "circle" ([ "cx" =: n x, "cy" =: n y, "r" =: n r ] <> as) []

ellipse :: Number -> Number -> Number -> Number -> Array Attr -> Svg
ellipse x y rx ry as =
  el "ellipse" ([ "cx" =: n x, "cy" =: n y, "rx" =: n rx, "ry" =: n ry ] <> as) []

path :: String -> Array Attr -> Svg
path d as = el "path" ([ "d" =: d ] <> as) []

polygon :: String -> Array Attr -> Svg
polygon pts as = el "polygon" ([ "points" =: pts ] <> as) []

-- | Points of a five pointed star centred on (x, y).
star :: Number -> Number -> Number -> String
star x y r = joinWith " " (map corner (range 0 9))
  where
  corner i =
    let
      a = toNumber i * pi / 5.0 - pi / 2.0
      rr = if even i then r else r * 0.45
    in
      n (x + rr * cos a) <> "," <> n (y + rr * sin a)

-- Eyes ---------------------------------------------------------------------

eyeX :: Number
eyeX = 42.0

eyeY :: Number
eyeY = -10.0

both :: (Number -> Array Svg) -> Array Svg
both f = f (-eyeX) <> f eyeX

roundEye :: String -> Number -> Array Svg
roundEye c x =
  [ circle x eyeY 30.0 ([ fill white ] <> ink)
  , circle (x + 4.0) (eyeY + 4.0) 13.0 [ fill c ]
  , circle (x - 1.0) (eyeY - 3.0) 5.0 [ fill white ]
  ]

arcEye :: String -> Number -> Number -> Number -> Array Svg
arcEye c ends mid x =
  [ path
      ( "M" <> n (x - 22.0) <> " " <> n (eyeY + ends)
          <> "Q" <> n x <> " " <> n (eyeY + mid)
          <> " " <> n (x + 22.0) <> " " <> n (eyeY + ends)
      )
      (pen c 7.0)
  ]

happyEye :: String -> Number -> Array Svg
happyEye c = arcEye c 10.0 (-26.0)

sleepyEye :: String -> Number -> Array Svg
sleepyEye c = arcEye c (-4.0) 22.0

-- | Eyes in a chosen colour. The colour goes on the pupil, the iris, the
-- | star or the line, whichever the style has.
eyes :: String -> Eyes -> Array Svg
eyes c = case _ of
  Round -> both (roundEye c)
  Dots -> both \x -> [ circle x eyeY 11.0 [ fill c ] ]
  Tall -> both \x ->
    [ ellipse x eyeY 20.0 32.0 ([ fill white ] <> ink)
    , ellipse x (eyeY + 6.0) 9.0 15.0 [ fill c ]
    , circle (x - 2.0) (eyeY - 2.0) 4.0 [ fill white ]
    ]
  Happy -> both (happyEye c)
  Sleepy -> both (sleepyEye c)
  Wink -> roundEye c (-eyeX) <> happyEye c eyeX
  Starry -> both \x -> [ polygon (star x eyeY 28.0) ([ fill c ] <> ink) ]
  OneEye ->
    [ circle 0.0 eyeY 44.0 ([ fill white ] <> ink)
    , circle 0.0 (eyeY + 4.0) 22.0 [ fill c ]
    , circle 0.0 (eyeY + 4.0) 11.0 [ fill outline ]
    , circle (-8.0) (eyeY - 6.0) 6.0 [ fill white ]
    ]
  Specs ->
    both
      ( \x ->
          [ circle x eyeY 30.0 [ fill white, "stroke" =: outline, "stroke-width" =: "7" ]
          , circle x (eyeY + 2.0) 10.0 [ fill c ]
          ]
      )
      <> [ path ("M-12 " <> n eyeY <> "H12") (pen outline 7.0) ]

-- Eyelids ------------------------------------------------------------------

type Eyeball = { x :: Number, rx :: Number, ry :: Number }

-- | The open eyeballs of a style. Styles drawn as dots, lines or stars have
-- | none, so eyelids do nothing on them.
eyeballs :: Eyes -> Array Eyeball
eyeballs = case _ of
  Round -> [ { x: -eyeX, rx: 30.0, ry: 30.0 }, { x: eyeX, rx: 30.0, ry: 30.0 } ]
  Tall -> [ { x: -eyeX, rx: 20.0, ry: 32.0 }, { x: eyeX, rx: 20.0, ry: 32.0 } ]
  Wink -> [ { x: -eyeX, rx: 30.0, ry: 30.0 } ]
  OneEye -> [ { x: 0.0, rx: 44.0, ry: 44.0 } ]
  Specs -> [ { x: -eyeX, rx: 30.0, ry: 30.0 }, { x: eyeX, rx: 30.0, ry: 30.0 } ]
  _ -> []

-- | An eyelid covers the top of an eyeball down to a straight edge. `outer`
-- | and `inner` say how far down the edge sits at the side away from the nose
-- | and at the side next to it, from -1 at the top of the eye to 1 at the
-- | bottom.
lid :: String -> Number -> Number -> Eyeball -> Svg
lid c outer inner { x, rx, ry } =
  path
    ( "M" <> n (x - rx * sqrt (1.0 - kl * kl)) <> " " <> n (eyeY + ry * kl)
        <> "A" <> n rx <> " " <> n ry <> " 0 "
        <> (if kl + kr > 0.0 then "1" else "0")
        <> " 1 "
        <> n (x + rx * sqrt (1.0 - kr * kr))
        <> " "
        <> n (eyeY + ry * kr)
        <> "Z"
    )
    ([ fill c ] <> ink)
  where
  middle = (outer + inner) / 2.0
  kl = if x < 0.0 then outer else if x > 0.0 then inner else middle
  kr = if x < 0.0 then inner else if x > 0.0 then outer else middle

lids :: String -> Eyes -> Lids -> Array Svg
lids c style = case _ of
  NoLids -> []
  HalfLids -> map (lid c (-0.2) (-0.2)) (eyeballs style)
  HeavyLids -> map (lid c 0.3 0.3) (eyeballs style)
  AngryLids -> map (lid c (-0.75) 0.1) (eyeballs style)
  SadLids -> map (lid c 0.1 (-0.75)) (eyeballs style)

-- Mouths -------------------------------------------------------------------

-- | Mouths in a chosen line colour.
mouth :: String -> Mouth -> Array Svg
mouth c = case _ of
  Smile -> [ path "M-26 42Q0 68 26 42" (pen c 6.0) ]
  Flat -> [ path "M-20 52H20" (pen c 6.0) ]
  Oh -> [ ellipse 0.0 54.0 12.0 15.0 (edged "#5a1e2c" c) ]
  Grin ->
    [ path "M-30 40H30Q30 72 0 72Q-30 72 -30 40Z" (edged "#5a1e2c" c)
    , ellipse 0.0 63.0 13.0 6.0 [ fill "#ff7a90" ]
    ]
  Tongue ->
    [ path "M-8 52V62A8 8 0 0 0 8 62V52Z" (edged "#ff7a90" c)
    , path "M-26 44Q0 62 26 44" (pen c 6.0)
    ]
  Zigzag -> [ path "M-28 50L-14 42L0 54L14 42L28 50" (pen c 6.0) ]
  NoMouth -> []

-- Toppers ------------------------------------------------------------------

-- | `flat` is a cut-out standing on top of the head. The renderer turns it
-- | with the head and hides its base behind the head. `front` is drawn over
-- | the head and looks the same from every side.
topper :: Tones -> Topper -> { flat :: Array Svg, front :: Array Svg }
topper { main, accent } = case _ of
  NoTopper -> { flat: [], front: [] }
  Crown ->
    { flat:
        [ polygon "-48,22 -56,-44 -27,-16 0,-56 27,-16 56,-44 48,22" ([ fill main ] <> ink)
        , circle 0.0 (-6.0) 7.0 ([ fill accent ] <> ink)
        ]
    , front: []
    }
  PartyHat ->
    { flat:
        [ polygon "-42,24 0,-84 42,24" ([ fill main ] <> ink)
        , circle (-8.0) (-20.0) 6.0 [ fill accent ]
        , circle 12.0 (-2.0) 6.0 [ fill white ]
        , circle 2.0 (-46.0) 5.0 [ fill accent ]
        , circle 0.0 (-86.0) 12.0 ([ fill white ] <> ink)
        ]
    , front: []
    }
  Propeller ->
    { flat:
        [ path "M0 16V-34" (pen outline 8.0)
        , ellipse (-27.0) (-36.0) 27.0 9.0 ([ fill main ] <> ink)
        , ellipse 27.0 (-36.0) 27.0 9.0 ([ fill main ] <> ink)
        , circle 0.0 (-36.0) 8.0 ([ fill accent ] <> ink)
        ]
    , front: []
    }
  Sprout ->
    { flat:
        [ path "M0 16Q-5 -14 0 -34" (pen outline 7.0)
        , path "M0 -34Q-36 -62 -48 -30Q-22 -20 0 -34Z" ([ fill main ] <> ink)
        , path "M0 -34Q36 -62 48 -30Q22 -20 0 -34Z" ([ fill accent ] <> ink)
        ]
    , front: []
    }
  Beanie ->
    { flat: []
    , front:
        [ path "M-88 42A117 117 0 0 1 88 42Z" ([ fill main ] <> ink)
        , el "rect"
            ( [ "x" =: "-95", "y" =: "30", "width" =: "190", "height" =: "24", "rx" =: "12", fill accent ]
                <> ink
            )
            []
        , circle 0.0 (-8.0) 16.0 ([ fill white ] <> ink)
        ]
    }
  Antenna ->
    { flat:
        [ path "M0 16V-34" (pen outline 7.0)
        , polygon (star 0.0 (-50.0) 22.0) ([ fill main ] <> ink)
        ]
    , front: []
    }
  Bow ->
    { flat:
        [ path "M0 -14C-16 -48 -58 -52 -60 -18C-62 16 -20 12 0 -14Z" ([ fill main ] <> ink)
        , path "M0 -14C16 -48 58 -52 60 -18C62 16 20 12 0 -14Z" ([ fill main ] <> ink)
        , ellipse 0.0 (-14.0) 12.0 15.0 ([ fill accent ] <> ink)
        ]
    , front: []
    }

-- | How far a topper reaches above the top of the head, as a negative
-- | number. The frame grows by this much so that tall toppers are not cut
-- | off.
topperTop :: Topper -> Number
topperTop = case _ of
  NoTopper -> 0.0
  Crown -> -60.0
  PartyHat -> -102.0
  Propeller -> -48.0
  Sprout -> -62.0
  Beanie -> -28.0
  Antenna -> -76.0
  Bow -> -52.0

-- Gallery thumbnails -------------------------------------------------------

thumb :: String -> Array Svg -> Svg
thumb viewBox = el "svg" [ "viewBox" =: viewBox, "class" =: "thumb-svg" ]

nothingMark :: Number -> Number -> Array Svg
nothingMark x y =
  [ circle x y 16.0 [ fill "none", "stroke" =: "#9aa5b1", "stroke-width" =: "4" ]
  , path
      ("M" <> n (x - 11.0) <> " " <> n (y + 11.0) <> "L" <> n (x + 11.0) <> " " <> n (y - 11.0))
      [ fill "none", "stroke" =: "#9aa5b1", "stroke-width" =: "4", "stroke-linecap" =: "round" ]
  ]

thumbTones :: Tones
thumbTones = { main: "#ff70a6", accent: "#4a4e69" }

eyesThumb :: Eyes -> Svg
eyesThumb e = thumb "-90 -64 180 108" case e of
  Starry -> eyes "#ffd23f" e
  OneEye -> eyes "#3a86ff" e
  _ -> eyes outline e

lidsThumb :: Lids -> Svg
lidsThumb l = thumb "-90 -64 180 108" case l of
  NoLids -> nothingMark 0.0 (-10.0)
  _ -> eyes outline Round <> lids "#9aa5b1" Round l

mouthThumb :: Mouth -> Svg
mouthThumb m = thumb "-55 24 110 64" case m of
  NoMouth -> nothingMark 0.0 56.0
  _ -> mouth outline m

topperThumb :: Topper -> Svg
topperThumb t = thumb "-110 -108 220 170" case t of
  NoTopper -> [ dome ] <> nothingMark 0.0 (-40.0)
  _ -> let p = topper thumbTones t in p.flat <> [ dome ] <> p.front
  where
  dome = circle 0.0 115.0 115.0 ([ fill "#f4f1de" ] <> ink)
