-- | Turns a design into SVG. `figure` is the live content, `document` wraps
-- | it in a standalone <svg> element for export.
module Spronk.Render
  ( figure
  , document
  , textureSize
  ) where

import Prelude

import Data.Array (mapMaybe, range)
import Data.Int (toNumber)
import Data.Foldable (foldMap)
import Data.Maybe (Maybe(..), maybe)
import Data.Number (abs, cos, floor, pi, sin, sqrt)
import Spronk.Extras (extra, shapes)
import Spronk.Geometry (Layer(..), bodyBot, bodyR, bodyTop, cx, headR, headY, rBot, rTop, strokeD)
import Spronk.Model (Design, Stroke, frame)
import Spronk.Parts (eyes, ink, lids, mouth, resolve, topper)
import Spronk.Svg (Attr, Svg, el, n, (=:))

headShape :: Array Attr -> Svg
headShape as = el "circle" ([ "cx" =: n cx, "cy" =: n headY, "r" =: n headR ] <> as) []

bodyShape :: Array Attr -> Svg
bodyShape as = el "path" ([ "d" =: d ] <> as) []
  where
  d = "M" <> n (cx - rTop) <> " " <> n bodyTop
    <> "L" <> n (cx + rTop) <> " " <> n bodyTop
    <> "L" <> n (cx + rBot) <> " " <> n bodyBot
    <> "Q" <> n cx <> " " <> n (bodyBot + 16.0) <> " " <> n (cx - rBot) <> " " <> n bodyBot
    <> "Z"

strokeOn :: Number -> Layer -> Stroke -> Maybe Svg
strokeOn rot layer st = case strokeD rot layer st.pts of
  "" -> Nothing
  d -> Just $ el "path"
    [ "d" =: d
    , "fill" =: "none"
    , "stroke" =: st.color
    , "stroke-width" =: n st.width
    , "stroke-linecap" =: "round"
    , "stroke-linejoin" =: "round"
    ]
    []

-- | The face sits at the front of the head. Turning the figure slides it
-- | sideways and squashes it, and it is hidden once it faces away.
face :: Number -> Design -> Array Svg
face rot d =
  if c < 0.08 then []
  else
    [ el "g"
        [ "transform" =:
            ( "translate(" <> n (cx + headR * sin rot) <> " " <> n (headY + 4.0) <> ") scale("
                <> show c
                <> " 1)"
            )
        ]
        ( eyes (paint d.eyesPaint) d.eyes
            <> lids (paint d.lidsPaint) d.eyes d.lids
            <> mouth (paint d.mouthPaint) d.mouth
        )
    ]
  where
  c = cos rot
  paint = resolve d.scheme

-- | A cut-out plane through the middle of the head, turned with the figure.
-- | Seen from the front it is unchanged; as the figure turns it narrows to a
-- | line and then shows its other side.
turned :: Number -> Array Attr -> Array Svg -> Svg
turned rot extra =
  el "g"
    ( [ "transform" =:
          ("translate(" <> n cx <> " 0) scale(" <> show (cos rot) <> " 1) translate(" <> n (-cx) <> " 0)")
      ]
        <> extra
    )

-- | The half of the cut-out plane that has swung towards the viewer, minus
-- | the disc where the plane passes through the head. Used to clip the copy
-- | of the cut-outs that is drawn over the head.
nearHalf :: Number -> String
nearHalf rot =
  "M" <> n cx <> " -3000H" <> n (cx + side * 3000.0) <> "V3000H" <> n cx
    <> "V" <> n (headY + headR)
    <> "A" <> n headR <> " " <> n headR <> " 0 0 " <> (if side > 0.0 then "0" else "1") <> " "
    <> n cx <> " " <> n (headY - headR)
    <> "Z"
  where
  -- The right side of the plane swings away when the face turns right.
  side = if sin rot < 0.0 then 1.0 else -1.0

-- | Pixels along each side of the square picture that is wrapped around the
-- | figure.
textureSize :: Number
textureSize = 512.0

-- | The picture as a reusable element. It is defined once and every cell of
-- | the wrap refers to it.
textureDef :: String -> Svg
textureDef url =
  el "image"
    [ "id" =: "tex"
    , "href" =: url
    , "width" =: n textureSize
    , "height" =: n textureSize
    , "preserveAspectRatio" =: "none"
    ]
    []

-- | A picture wrapped around the figure like a label around a bottle: its
-- | width runs once around, with its middle at the face, and its height runs
-- | from the top of the head to the base. The surface is cut into small
-- | cells, and each cell shows its piece of the picture squeezed to fit.
wrap :: Number -> { head :: Array Svg, body :: Array Svg }
wrap rot =
  { head: rows headTop (bodyTop + 38.0) 36 \y ->
      let
        dy = y - headY
      in
        sqrt (max 0.0 (headR * headR - dy * dy))
  , body: rows bodyTop bodyBot 20 \y -> bodyR ((y - bodyTop) / (bodyBot - bodyTop))
  }
  where
  headTop = headY - headR
  span = bodyBot - headTop
  cols = 12
  rows y0 y1 count radius = range 0 (count - 1) >>= \j ->
    let
      step = (y1 - y0) / toNumber count
      top = y0 + step * toNumber j
    in
      mapMaybe (cell top step (radius (top + step / 2.0))) (range 0 (cols - 1))
  cell top step r k =
    let
      a0 = -pi / 2.0 + pi * toNumber k / toNumber cols
      a1 = -pi / 2.0 + pi * toNumber (k + 1) / toNumber cols
      x0 = cx + r * sin a0
      w = r * (sin a1 - sin a0)
      turnsAt a = (a - rot) / (2.0 * pi) + 0.5
      u0 = turnsAt a0 - floor (turnsAt a0)
      du = (a1 - a0) / (2.0 * pi)
    in
      if w < 0.3 then Nothing
      else Just $ el "svg"
        [ "x" =: n (x0 - 0.4)
        , "y" =: n (top - 0.4)
        , "width" =: n (w + 0.8)
        , "height" =: n (step + 0.8)
        , "viewBox" =:
            ( show (u0 * textureSize) <> " " <> show ((top - headTop) / span * textureSize) <> " "
                <> show (du * textureSize)
                <> " "
                <> show (step / span * textureSize)
            )
        , "preserveAspectRatio" =: "none"
        ]
        -- The second copy covers the cells that straddle the seam at the back.
        ( [ el "use" [ "href" =: "#tex" ] [] ]
            <> if u0 + du > 1.0 then [ el "use" [ "href" =: "#tex", "x" =: n textureSize ] [] ] else []
        )

-- | The figure for a turn angle. A picture, if there is one, is expected to
-- | be defined elsewhere in the same document under the id `tex`.
figure :: Number -> Design -> Array Svg
figure rot d =
  [ el "defs" []
      [ el "clipPath" [ "id" =: "clip-head" ] [ headShape [] ]
      , el "clipPath" [ "id" =: "clip-body" ] [ bodyShape [] ]
      , el "clipPath" [ "id" =: "clip-near" ]
          [ el "path" [ "d" =: nearHalf rot ] [] ]
      ]
  , el "ellipse"
      [ "cx" =: n cx
      , "cy" =: n (bodyBot + 8.0)
      , "rx" =: n (rBot + 22.0)
      , "ry" =: "14"
      , "fill" =: "#000000"
      , "fill-opacity" =: "0.12"
      ]
      []
  , el "g" [] (if edgeOn then [] else [ turned rot [] cutOuts ])
  , el "g" [] sticking.back
  , bodyShape [ "fill" =: d.scheme.c1 ]
  , el "g" [ "clip-path" =: "url(#clip-body)" ]
      (picture.body <> mapMaybe (strokeOn rot BodyLayer) d.strokes)
  , bodyShape ([ "fill" =: "none" ] <> ink)
  , headShape [ "fill" =: d.scheme.c1 ]
  , el "g" [ "clip-path" =: "url(#clip-head)" ]
      (picture.head <> mapMaybe (strokeOn rot HeadLayer) d.strokes <> face rot d)
  , headShape ([ "fill" =: "none" ] <> ink)
  , el "g" [] sticking.front
  , el "g" []
      ( if edgeOn || abs (sin rot) < 0.02 then []
        else [ turned rot [ "clip-path" =: "url(#clip-near)" ] cutOuts ]
      )
  , el "g" [ "transform" =: top ] part.front
  ]
  where
  paint = resolve d.scheme
  top = "translate(" <> n cx <> " " <> n (headY - headR) <> ")"
  part = topper { main: paint d.topperPaint, accent: d.scheme.c2 } d.topper
  sticking = foldMap (\w -> extra rot { main: paint w.paint, accent: d.scheme.c3 } w.kind) d.extras
  own = if d.custom.on then shapes (paint d.custom.paint) d.custom.mirror d.custom.shapes else []
  -- Everything that stands in the plane through the middle of the head. It
  -- is drawn once behind the head, and the half that has swung towards the
  -- viewer is drawn again over the head.
  cutOuts = [ el "g" [ "transform" =: top ] part.flat ] <> sticking.flat <> own
  edgeOn = abs (cos rot) < 0.02
  picture = case d.texture of
    Nothing -> { head: [], body: [] }
    Just _ -> wrap rot

-- | A standalone SVG document, sized to the design's frame.
document :: Number -> Design -> Svg
document rot d =
  el "svg"
    [ "xmlns" =: "http://www.w3.org/2000/svg"
    , "viewBox" =: (n f.x <> " " <> n f.y <> " " <> n f.w <> " " <> n f.h)
    , "width" =: n f.w
    , "height" =: n f.h
    ]
    (maybe [] (\url -> [ el "defs" [] [ textureDef url ] ]) d.texture <> figure rot d)
  where
  f = frame d
