-- | Application state and the pure update function.
module Spronk.Model
  ( Design
  , Stroke
  , Worn
  , Custom
  , Frame
  , Target(..)
  , Mode(..)
  , State
  , Action(..)
  , initial
  , frame
  , update
  ) where

import Prelude

import Data.Array (any, dropEnd, elemIndex, filter, init, last, length, snoc, (!!))
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (abs, min) as N
import Data.Number (pi)
import Spronk.Extras (Extra, allExtras, defaultExtraPaint, extraTop, shapePad, shapesBounds)
import Spronk.Geometry (Pt, SurfPt, cx, headR, unproject, viewH, viewW)
import Spronk.Parts (Eyes(..), Lids(..), Mouth(..), Paint(..), Scheme, Topper(..), allEyes, allLids, allMouths, allToppers, defaultEyesPaint, defaultLidsPaint, defaultMouthPaint, defaultTopperPaint, palette, topperTop)

-- | `pts` holds surface coordinates. Nothing marks a gap where the pointer
-- | left the figure.
type Stroke =
  { color :: String
  , width :: Number
  , pts :: Array (Maybe SurfPt)
  }

-- | An extra that is switched on, with its own paint.
type Worn = { kind :: Extra, paint :: Paint }

-- | Shapes the user drew around the head, as outlines in figure units. With
-- | `mirror` on, every outline is also drawn flipped across the centre line.
type Custom = { on :: Boolean, shapes :: Array (Array Pt), mirror :: Boolean, paint :: Paint }

-- | Something whose colour can be chosen. At most one colour picker is open
-- | at a time.
data Target
  = SchemeSlot Int
  | EyesTarget
  | LidsTarget
  | MouthTarget
  | TopperTarget
  | ExtraTarget Extra
  | CustomTarget

derive instance Eq Target

-- | The part of the plane that is shown, in figure units.
type Frame = { x :: Number, y :: Number, w :: Number, h :: Number }

type Design =
  { scheme :: Scheme
  , eyes :: Eyes
  , eyesPaint :: Paint
  , lids :: Lids
  , lidsPaint :: Paint
  , mouth :: Mouth
  , mouthPaint :: Paint
  , topper :: Topper
  , topperPaint :: Paint
  , extras :: Array Worn
  , custom :: Custom
  , texture :: Maybe String
  , strokes :: Array Stroke
  }

data Mode = Draw | Turn

derive instance Eq Mode

-- | The revision counters let the view update only what changed: `figRev`
-- | for anything that changes the drawn figure, `uiRev` for anything that
-- | changes the controls, `liveRev` for the stroke that is being drawn right
-- | now, `pngRev` for the exported picture.
type State =
  { design :: Design
  , rot :: Number
  , mode :: Mode
  , penColor :: String
  , penWidth :: Number
  , live :: Maybe Stroke
  , dragX :: Maybe Number
  , spinning :: Boolean
  , shaping :: Boolean
  , openPaint :: Maybe Target
  , png :: Maybe String
  , figRev :: Int
  , uiRev :: Int
  , liveRev :: Int
  , pngRev :: Int
  }

-- | `Down` and `Move` carry the pointer position as fractions of the frame,
-- | from 0 to 1 in both directions. `ShapeDown` and `ShapeMove` do the same
-- | for the pad where a custom shape is drawn.
data Action
  = SetScheme Int String
  | SetEyes Eyes
  | StepEyes Int
  | SetEyesPaint Paint
  | SetLids Lids
  | StepLids Int
  | SetLidsPaint Paint
  | SetMouth Mouth
  | StepMouth Int
  | SetMouthPaint Paint
  | SetTopper Topper
  | StepTopper Int
  | SetTopperPaint Paint
  | ToggleExtra Extra
  | SetExtraPaint Extra Paint
  | ToggleCustom
  | ShapeDown Pt
  | ShapeMove Pt
  | ShapeUp
  | ToggleMirror
  | UndoShape
  | ClearShapes
  | SetTexture (Maybe String)
  | SetCustomPaint Paint
  | TogglePaint Target
  | SetMode Mode
  | SetPenColor String
  | SetPenWidth Number
  | Down Pt
  | Move Pt
  | Up
  | Undo
  | Clear
  | Front
  | Back
  | ToggleSpin
  | Tick
  | ShowPng String
  | ClosePng
  | Surprise
      { c1 :: Int
      , c2 :: Int
      , c3 :: Int
      , eyes :: Int
      , lids :: Int
      , mouth :: Int
      , topper :: Int
      , extra :: Int
      }

initial :: State
initial =
  { design:
      { scheme: { c1: "#2ec4b6", c2: "#4a4e69", c3: "#ff70a6" }
      , eyes: Round
      , eyesPaint: defaultEyesPaint Round
      , lids: NoLids
      , lidsPaint: defaultLidsPaint
      , mouth: Smile
      , mouthPaint: defaultMouthPaint
      , topper: NoTopper
      , topperPaint: defaultTopperPaint
      , extras: []
      , custom: { on: false, shapes: [], mirror: true, paint: Slot3 }
      , texture: Nothing
      , strokes: []
      }
  , rot: 0.0
  , mode: Draw
  , penColor: "#1d1d2b"
  , penWidth: 12.0
  , live: Nothing
  , dragX: Nothing
  , spinning: false
  , shaping: false
  , openPaint: Nothing
  , png: Nothing
  , figRev: 0
  , uiRev: 0
  , liveRev: 0
  , pngRev: 0
  }

-- | The frame for a design. It is the plain 400 by 560 view for a bare head,
-- | and grows upwards and sideways when a tall topper, an extra or a custom
-- | shape reaches past it, so that nothing is cut off.
frame :: Design -> Frame
frame d = { x: left, y: top, w: right - left, h: viewH - top }
  where
  margin = 14.0
  headTop = 70.0
  shape =
    if d.custom.on then shapesBounds d.custom.mirror d.custom.shapes
    else { minX: 0.0, maxX: viewW, minY: 0.0 }
  reach = foldl N.min (N.min shape.minY (headTop + topperTop d.topper))
    (map (\w -> headTop + extraTop w.kind) d.extras)
  top = if reach < 0.0 then reach - margin else 0.0
  left = if shape.minX < 0.0 then shape.minX - margin else 0.0
  right = if shape.maxX > viewW then shape.maxX + margin else viewW

-- | A pointer position given as fractions of the frame, in figure units.
inFrame :: Design -> Pt -> Pt
inFrame d p = { x: f.x + p.x * f.w, y: f.y + p.y * f.h }
  where
  f = frame d

-- | A pointer position given as fractions of the shape pad, in figure units.
-- | With mirroring on, drawing is kept to the right of the centre line.
inShapePad :: Boolean -> Pt -> Pt
inShapePad mirror p = { x: if mirror then max cx x else x, y: shapePad.y + p.y * shapePad.h }
  where
  x = shapePad.x + p.x * shapePad.w

-- | The item `d` places after `x`, wrapping around at both ends.
step :: forall a. Eq a => Array a -> Int -> a -> a
step xs d x = pick xs (fromMaybe 0 (elemIndex x xs) + d) x

-- | The item at index `i` modulo the length, or `fallback` for an empty array.
pick :: forall a. Array a -> Int -> a -> a
pick xs i fallback = case length xs of
  0 -> fallback
  len -> fromMaybe fallback (xs !! (((i `mod` len) + len) `mod` len))

fig :: State -> State
fig s = s { figRev = s.figRev + 1 }

ui :: State -> State
ui s = s { uiRev = s.uiRev + 1 }

live :: State -> State
live s = s { liveRev = s.liveRev + 1 }

restyle :: (Design -> Design) -> State -> State
restyle f s = fig (ui (s { design = f s.design }))

-- | Choosing a part resets its paint to the default for that part.
withEyes :: Eyes -> Design -> Design
withEyes e d = if e == d.eyes then d else d { eyes = e, eyesPaint = defaultEyesPaint e }

withLids :: Lids -> Design -> Design
withLids l d = if l == d.lids then d else d { lids = l, lidsPaint = defaultLidsPaint }

withMouth :: Mouth -> Design -> Design
withMouth m d = if m == d.mouth then d else d { mouth = m, mouthPaint = defaultMouthPaint }

withTopper :: Topper -> Design -> Design
withTopper t d = if t == d.topper then d else d { topper = t, topperPaint = defaultTopperPaint }

wear :: Extra -> Worn
wear kind = { kind, paint: defaultExtraPaint kind }

-- | Change the user's outlines and redraw the figure.
reshape :: (Array (Array Pt) -> Array (Array Pt)) -> State -> State
reshape f s = fig (s { design = s.design { custom = s.design.custom { shapes = f s.design.custom.shapes } } })

-- | Move the stroke in progress, if any, into the design.
commit :: State -> State
commit s = case s.live of
  Nothing -> s
  Just st ->
    fig (live (s { live = Nothing, design = s.design { strokes = snoc s.design.strokes st } }))

update :: Action -> State -> State
update action s = case action of
  SetScheme slot c -> restyle
    ( \x -> x
        { scheme = case slot of
            1 -> x.scheme { c1 = c }
            2 -> x.scheme { c2 = c }
            _ -> x.scheme { c3 = c }
        }
    )
    s
  SetEyes e -> restyle (withEyes e) s
  StepEyes d -> restyle (\x -> withEyes (step allEyes d x.eyes) x) s
  SetEyesPaint p -> restyle (_ { eyesPaint = p }) s
  SetLids l -> restyle (withLids l) s
  StepLids d -> restyle (\x -> withLids (step allLids d x.lids) x) s
  SetLidsPaint p -> restyle (_ { lidsPaint = p }) s
  SetMouth m -> restyle (withMouth m) s
  StepMouth d -> restyle (\x -> withMouth (step allMouths d x.mouth) x) s
  SetMouthPaint p -> restyle (_ { mouthPaint = p }) s
  SetTopper t -> restyle (withTopper t) s
  StepTopper d -> restyle (\x -> withTopper (step allToppers d x.topper) x) s
  SetTopperPaint p -> restyle (_ { topperPaint = p }) s
  ToggleExtra e -> restyle
    ( \x -> x
        { extras =
            if any (\w -> w.kind == e) x.extras then filter (\w -> w.kind /= e) x.extras
            else snoc x.extras (wear e)
        }
    )
    s
  SetExtraPaint e p -> restyle
    (\x -> x { extras = map (\w -> if w.kind == e then w { paint = p } else w) x.extras })
    s
  ToggleCustom -> restyle
    (\x -> x { custom = x.custom { on = not x.custom.on, paint = Slot3 } })
    (s { shaping = false })
  ShapeDown frac -> reshape (\xs -> snoc xs [ inShapePad s.design.custom.mirror frac ]) (s { shaping = true })
  ShapeMove frac ->
    if not s.shaping then s
    else
      let
        p = inShapePad s.design.custom.mirror frac
        far = case last s.design.custom.shapes >>= last of
          Nothing -> true
          Just q -> N.abs (p.x - q.x) + N.abs (p.y - q.y) > 3.0
      in
        if far then reshape (\xs -> fromMaybe [] (init xs) <> [ fromMaybe [] (last xs) <> [ p ] ]) s
        else s
  ShapeUp ->
    if s.shaping then
      ui (reshape (filter (\pts -> length pts >= 3)) (s { shaping = false }))
    else s
  ToggleMirror -> restyle (\x -> x { custom = x.custom { mirror = not x.custom.mirror } }) s
  UndoShape -> ui (reshape (dropEnd 1) (s { shaping = false }))
  ClearShapes -> ui (reshape (const []) (s { shaping = false }))
  SetTexture t -> restyle (_ { texture = t }) s
  SetCustomPaint p -> restyle (\x -> x { custom = x.custom { paint = p } }) s
  TogglePaint t -> ui (s { openPaint = if s.openPaint == Just t then Nothing else Just t })
  SetMode m -> ui ((commit s) { mode = m, dragX = Nothing })
  SetPenColor c -> ui (s { penColor = c, mode = Draw })
  SetPenWidth w -> ui (s { penWidth = w, mode = Draw })

  Down frac ->
    let
      p = inFrame s.design frac
    in
      case s.mode of
        Draw ->
          let
            s' = commit s
          in
            live $ ui $ s'
              { spinning = false
              , live = Just
                  { color: s'.penColor
                  , width: s'.penWidth
                  , pts: [ unproject s'.rot p ]
                  }
              }
        Turn -> ui (s { dragX = Just p.x, spinning = false })

  Move frac ->
    let
      p = inFrame s.design frac
    in
      case s.mode of
        Draw -> case s.live of
          Nothing -> s
          Just st -> live (s { live = Just (st { pts = snoc st.pts (unproject s.rot p) }) })
        Turn -> case s.dragX of
          Nothing -> s
          Just x0 -> fig (s { rot = s.rot + (p.x - x0) / headR, dragX = Just p.x })

  Up -> (commit s) { dragX = Nothing }

  Undo -> restyle (\x -> x { strokes = dropEnd 1 x.strokes }) (s { live = Nothing })
  Clear -> restyle (_ { strokes = [] }) (s { live = Nothing })
  Front -> fig (ui (s { rot = 0.0, spinning = false }))
  Back -> fig (ui ((commit s) { rot = pi, spinning = false }))
  ToggleSpin -> ui ((commit s) { spinning = not s.spinning })
  Tick -> if s.spinning then fig (s { rot = s.rot + 0.07 }) else s

  ShowPng url -> s { png = Just url, pngRev = s.pngRev + 1 }
  ClosePng -> s { png = Nothing, pngRev = s.pngRev + 1 }

  Surprise r -> restyle
    ( \x ->
        withEyes (pick allEyes r.eyes x.eyes)
          $ withLids (pick allLids r.lids x.lids)
          $ withMouth (pick allMouths r.mouth x.mouth)
          $ withTopper (pick allToppers r.topper x.topper)
          $ x
              { scheme =
                  { c1: pick palette r.c1 x.scheme.c1
                  , c2: pick palette r.c2 x.scheme.c2
                  , c3: pick palette r.c3 x.scheme.c3
                  }
              , extras = pick ([ [] ] <> map (pure <<< wear) allExtras) r.extra x.extras
              }
    )
    s
