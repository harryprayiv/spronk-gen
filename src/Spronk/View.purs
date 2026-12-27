-- | The Deku user interface. All state lives in one fold over the action
-- | stream. The view only reads state and pushes actions.
module Spronk.View
  ( app
  ) where

import Prelude

import Control.Alt ((<|>))
import Control.Monad.Except (runExcept)
import Data.Array (any)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested ((/\))
import Deku.Attribute (Attribute, cb, cb', prop', unsafeAttribute)
import Deku.Control (blank, elementify2, text, text_, (<#~>))
import Deku.Core (Nut)
import Deku.Do as Deku
import Deku.Hooks (useMemoized, useState')
import Effect (Effect)
import Effect.Random (randomInt)
import FRP.Event (Event, filterMap, fold, mapAccum)
import FRP.Event.Time (interval)
import Foreign (readString)
import Graphics.Canvas (canvasToDataURL, drawImageScale, getCanvasElementById, getContext2D, setCanvasDimensions, tryLoadImage)
import JSURI (encodeURIComponent)
import Spronk.Extras (allExtras, customThumb, extraName, extraThumb, shapePad, shapesD)
import Spronk.Geometry (Layer(..), Pt, cx, headR, headY, strokeD)
import Spronk.Model (Action(..), Design, Mode(..), State, Target(..), frame, initial, update)
import Spronk.Parts (Lids(..), Mouth(..), Paint(..), Scheme, Topper(..), allEyes, allLids, allMouths, allToppers, eyesThumb, lidsThumb, mouthThumb, palette, penColors, penWidths, resolve, topperThumb)
import Spronk.Render (document, figure, textureSize)
import Spronk.Svg (Svg, el, n, render, toNut)
import Web.DOM.Element as Element
import Web.Event.Event as WE
import Web.Event.EventTarget (addEventListener, eventListener)
import Web.File.File as File
import Web.File.FileList as FileList
import Web.File.FileReader as FileReader
import Web.HTML.Event.EventTypes (load)
import Web.HTML.HTMLInputElement as Input
import Web.UIEvent.MouseEvent as ME

type Att = Event (Attribute Void)

h :: String -> Array Att -> Array Nut -> Nut
h = elementify2

at :: String -> String -> Att
at key v = pure (unsafeAttribute { key, value: prop' v })

atE :: String -> Event String -> Att
atE key = map \v -> unsafeAttribute { key, value: prop' v }

on :: String -> (WE.Event -> Effect Unit) -> Att
on key f = pure (unsafeAttribute { key, value: cb' (cb f) })

onE :: String -> Event (WE.Event -> Effect Unit) -> Att
onE key = map \f -> unsafeAttribute { key, value: cb' (cb f) }

-- | Pass a state through only when the chosen revision counter has changed.
distinctOn :: (State -> Int) -> Event State -> Event State
distinctOn key = filterMap identity <<< mapAccum go (-1)
  where
  go prev s = Tuple (key s) (if prev == key s then Nothing else Just s)

-- | Pointer position as fractions of the element that carries the listener.
pointerAt :: WE.Event -> Effect (Maybe Pt)
pointerAt e = case WE.currentTarget e >>= Element.fromEventTarget, ME.fromEvent e of
  Just target, Just me -> do
    r <- Element.getBoundingClientRect target
    pure
      if r.width > 0.0 && r.height > 0.0 then
        Just
          { x: (toNumber (ME.clientX me) - r.left) / r.width
          , y: (toNumber (ME.clientY me) - r.top) / r.height
          }
      else Nothing
  _, _ -> pure Nothing

svgDataUrl :: State -> String
svgDataUrl s =
  "data:image/svg+xml;charset=utf-8,"
    <> fromMaybe "" (encodeURIComponent (render (document s.rot s.design)))

frameBox :: Design -> String
frameBox d = n f.x <> " " <> n f.y <> " " <> n f.w <> " " <> n f.h
  where
  f = frame d

-- | Pixels in the exported PNG per figure unit.
pngScale :: Number
pngScale = 3.0

app :: Nut
app = Deku.do
  push /\ actions <- useState'
  state <- useMemoized
    (fold (flip update) initial (actions <|> (Tick <$ interval 60)) <|> pure initial)
  figEv <- useMemoized (distinctOn _.figRev state)
  uiEv <- useMemoized (distinctOn _.uiRev state)
  liveEv <- useMemoized (distinctOn _.liveRev state)
  pngEv <- useMemoized (distinctOn _.pngRev state)
  let
    pointer :: (Pt -> Action) -> WE.Event -> Effect Unit
    pointer mk e = pointerAt e >>= \p -> for_ p (push <<< mk)

    liveSvgPath :: Layer -> String -> Nut
    liveSvgPath layer clip =
      h "path"
        [ at "fill" "none"
        , at "stroke-linecap" "round"
        , at "stroke-linejoin" "round"
        , at "clip-path" clip
        , atE "d" (liveEv <#> \s -> maybe "" (\l -> strokeD s.rot layer l.pts) s.live)
        , atE "stroke" (liveEv <#> \s -> maybe "none" _.color s.live)
        , atE "stroke-width" (liveEv <#> \s -> maybe "1" (n <<< _.width) s.live)
        ]
        []

    stage :: Nut
    stage =
      h "svg"
        [ at "class" "stage"
        , atE "viewBox" (figEv <#> \s -> frameBox s.design)
        , atE "data-mode" (uiEv <#> \s -> if s.mode == Draw then "draw" else "turn")
        ]
        -- The picture that wraps around the figure is kept here, outside the
        -- part that is redrawn, so it is only loaded when it changes.
        [ h "defs" []
            [ h "image"
                [ at "id" "tex"
                , at "width" (n textureSize)
                , at "height" (n textureSize)
                , at "preserveAspectRatio" "none"
                , atE "href" (uiEv <#> \s -> fromMaybe "" s.design.texture)
                ]
                []
            ]
        , h "g" [] [ figEv <#~> \s -> toNut (el "g" [] (figure s.rot s.design)) ]
        , liveSvgPath BodyLayer "url(#clip-body)"
        , liveSvgPath HeadLayer "url(#clip-head)"
        -- The pad sits on top and is never replaced, so a pointer that went
        -- down on it keeps reporting moves while the figure below is redrawn.
        -- It always covers the whole frame.
        , h "rect"
            [ at "class" "pad"
            , atE "x" (figEv <#> \s -> n (frame s.design).x)
            , atE "y" (figEv <#> \s -> n (frame s.design).y)
            , atE "width" (figEv <#> \s -> n (frame s.design).w)
            , atE "height" (figEv <#> \s -> n (frame s.design).h)
            , at "fill" "transparent"
            , on "pointerdown" (pointer Down)
            , on "pointermove" (pointer Move)
            , on "pointerup" (const (push Up))
            , on "pointercancel" (const (push Up))
            , on "pointerleave" (const (push Up))
            ]
            []
        ]

    button :: String -> (State -> Boolean) -> Effect Unit -> Array Nut -> Nut
    button cls isOn act kids =
      h "button"
        [ at "type" "button"
        , atE "class" (uiEv <#> \s -> if isOn s then cls <> " on" else cls)
        , on "click" (const act)
        ]
        kids

    plain :: String -> String -> Action -> Nut
    plain cls label action = button cls (const false) (push action) [ text_ label ]

    swatch :: String -> (State -> String) -> (String -> Action) -> String -> Nut
    swatch cls current mk color =
      h "button"
        [ at "type" "button"
        , at "style" ("background:" <> color)
        , at "aria-label" color
        , atE "class" (uiEv <#> \s -> if current s == color then cls <> " on" else cls)
        , on "click" (const (push (mk color)))
        ]
        []

    widthButton :: Number -> Nut
    widthButton w =
      button "size" (\s -> s.penWidth == w) (push (SetPenWidth w))
        [ h "span" [ at "class" "dot", at "style" ("width:" <> n w <> "px;height:" <> n w <> "px") ] [] ]

    section :: String -> Array Nut -> Nut
    section title kids =
      h "section" [ at "class" "group" ] ([ h "h2" [] [ text_ title ] ] <> kids)

    -- The pieces below are rebuilt from the state each time the controls
    -- change, so nothing in them listens for events.

    -- A round button in the part's current colour. Pressing it opens or
    -- closes the colour choices for that part.
    pick :: State -> Target -> String -> String -> Nut
    pick s target label color =
      h "button"
        [ at "type" "button"
        , at "class" (if s.openPaint == Just target then "pick on" else "pick")
        , at "style" ("background:" <> color)
        , at "aria-label" "Colour"
        , on "click" (const (push (TogglePaint target)))
        ]
        [ text_ label ]

    -- The colour choices for one part, shown only while its picker is open:
    -- the three scheme colours, then fixed colours from the palette.
    paintChoices :: State -> Target -> Paint -> (Paint -> Action) -> Nut
    paintChoices s target current mk =
      if s.openPaint /= Just target then blank
      else
        h "div" [ at "class" "row paint" ]
          ( map (\(Tuple name p) -> chip "chip" name p)
              [ Tuple "1" Slot1, Tuple "2" Slot2, Tuple "3" Slot3 ]
              <> map (\c -> chip "swatch small" "" (Fixed c)) palette
          )
      where
      chip cls name p =
        h "button"
          [ at "type" "button"
          , at "class" (if p == current then cls <> " on" else cls)
          , at "style" ("background:" <> resolve s.design.scheme p)
          , on "click" (const (push (mk p)))
          ]
          [ text_ name ]

    -- The palette for one colour of the scheme, shown only while open.
    schemeChoices :: State -> Int -> (Scheme -> String) -> Nut
    schemeChoices s slot get =
      if s.openPaint /= Just (SchemeSlot slot) then blank
      else
        h "div" [ at "class" "row paint" ]
          ( palette <#> \c ->
              h "button"
                [ at "type" "button"
                , at "class" (if get s.design.scheme == c then "swatch small on" else "swatch small")
                , at "style" ("background:" <> c)
                , on "click" (const (push (SetScheme slot c)))
                ]
                []
          )

    -- A gallery of parts with step arrows, and at the end of the row the
    -- colour button for the part that is selected.
    gallery
      :: forall a
       . Eq a
      => Array a
      -> (State -> a)
      -> (a -> Action)
      -> (Int -> Action)
      -> (a -> Svg)
      -> (State -> Nut)
      -> Nut
    gallery items current set stepBy thumb colour =
      h "div" [ at "class" "gallery" ]
        ( [ plain "arrow" "\x2039" (stepBy (-1)) ]
            <> map
              ( \item ->
                  button "thumb" (\s -> current s == item) (push (set item))
                    [ toNut (thumb item) ]
              )
              items
            <> [ plain "arrow" "\x203a" (stepBy 1), uiEv <#~> colour ]
        )

    paintOf :: State -> Paint -> String
    paintOf s = resolve s.design.scheme

    -- The pad where shapes of your own are drawn. It shows the head from
    -- the front. With mirroring on, the left half is greyed out: you draw
    -- on the right and each shape appears on both sides.
    shaper :: Nut
    shaper =
      h "div" [ atE "class" (uiEv <#> \s -> if s.design.custom.on then "shaper" else "shaper off") ]
        [ h "svg"
            [ at "class" "shape-pad"
            , at "viewBox"
                (n shapePad.x <> " " <> n shapePad.y <> " " <> n shapePad.w <> " " <> n shapePad.h)
            ]
            [ h "path"
                [ atE "d" (figEv <#> \s -> shapesD s.design.custom.mirror s.design.custom.shapes)
                , atE "fill" (figEv <#> \s -> paintOf s s.design.custom.paint)
                , at "stroke" "#1d1d2b"
                , at "stroke-width" "5"
                , at "stroke-linejoin" "round"
                ]
                []
            , h "circle"
                [ at "cx" (n cx)
                , at "cy" (n headY)
                , at "r" (n headR)
                , atE "fill" (figEv <#> \s -> s.design.scheme.c1)
                , at "stroke" "#1d1d2b"
                , at "stroke-width" "5"
                ]
                []
            , h "rect"
                [ at "x" (n shapePad.x)
                , at "y" (n shapePad.y)
                , at "width" (n (cx - shapePad.x))
                , at "height" (n shapePad.h)
                , at "fill" "#9aa5b1"
                , atE "fill-opacity" (uiEv <#> \s -> if s.design.custom.mirror then "0.6" else "0")
                ]
                []
            , h "path"
                [ at "d" ("M" <> n cx <> " " <> n shapePad.y <> "V" <> n (shapePad.y + shapePad.h))
                , at "stroke" "#1d1d2b"
                , at "stroke-width" "3"
                , at "stroke-dasharray" "4 10"
                , at "stroke-linecap" "round"
                , atE "stroke-opacity" (uiEv <#> \s -> if s.design.custom.mirror then "1" else "0")
                ]
                []
            , h "rect"
                [ at "class" "pad"
                , at "x" (n shapePad.x)
                , at "y" (n shapePad.y)
                , at "width" (n shapePad.w)
                , at "height" (n shapePad.h)
                , at "fill" "transparent"
                , on "pointerdown" (pointer ShapeDown)
                , on "pointermove" (pointer ShapeMove)
                , on "pointerup" (const (push ShapeUp))
                , on "pointercancel" (const (push ShapeUp))
                , on "pointerleave" (const (push ShapeUp))
                ]
                []
            ]
        , h "div" [ at "class" "shaper-side" ]
            [ h "p" []
                [ text
                    ( uiEv <#> \s ->
                        if s.design.custom.mirror then
                            "Draw shapes on the right side. Start and end inside the head. Each one appears on both sides."
                        else "Draw shapes anywhere around the head. Start and end inside the head."
                    )
                ]
            , h "div" [ at "class" "row" ]
                [ button "btn" _.design.custom.mirror (push ToggleMirror) [ text_ "Mirror" ]
                , plain "btn" "Undo" UndoShape
                , plain "btn" "Clear" ClearShapes
                ]
            ]
        ]

    -- Read the chosen file, shrink it to a square on the hidden canvas, and
    -- keep the result as the picture that wraps around the figure.
    choosePicture :: WE.Event -> Effect Unit
    choosePicture e =
      for_ (WE.target e >>= Input.fromEventTarget) \input -> do
        chosen <- Input.files input
        for_ (chosen >>= FileList.item 0) \file -> do
          reader <- FileReader.fileReader
          done <- eventListener \_ -> do
            content <- FileReader.result reader
            case runExcept (readString content) of
              Right url -> shrinkPicture url
              Left _ -> pure unit
          addEventListener load done false (FileReader.toEventTarget reader)
          FileReader.readAsDataURL (File.toBlob file) reader
          Input.setValue "" input

    shrinkPicture :: String -> Effect Unit
    shrinkPicture url = do
      found <- getCanvasElementById "export-canvas"
      for_ found \canvas ->
        tryLoadImage url \loaded ->
          for_ loaded \image -> do
            setCanvasDimensions canvas { width: textureSize, height: textureSize }
            ctx <- getContext2D canvas
            drawImageScale ctx image 0.0 0.0 textureSize textureSize
            small <- canvasToDataURL canvas
            push (SetTexture (Just small))

    surprise :: Effect Unit
    surprise = do
      c1 <- randomInt 0 999
      c2 <- randomInt 0 999
      c3 <- randomInt 0 999
      eyes <- randomInt 0 999
      lids <- randomInt 0 999
      mouth <- randomInt 0 999
      topper <- randomInt 0 999
      extra <- randomInt 0 999
      push (Surprise { c1, c2, c3, eyes, lids, mouth, topper, extra })

    -- The link's href is filled in at the moment it is pressed, so the file
    -- is not rebuilt on every change.
    saveSvg :: Nut
    saveSvg =
      h "a"
        [ at "class" "btn save"
        , at "download" "spronk.svg"
        , at "href" "#"
        , onE "click"
            ( figEv <#> \s e ->
                for_ (WE.currentTarget e >>= Element.fromEventTarget)
                  (Element.setAttribute "href" (svgDataUrl s))
            )
        ]
        [ text_ "Save SVG" ]

    -- The current pose is rendered to SVG, loaded as an image, painted onto
    -- a hidden canvas and read back as a PNG with a transparent background.
    exportPng :: State -> Effect Unit
    exportPng s = do
      found <- getCanvasElementById "export-canvas"
      for_ found \canvas ->
        tryLoadImage (svgDataUrl s) \loaded ->
          for_ loaded \image -> do
            let
              f = frame s.design
              width = f.w * pngScale
              height = f.h * pngScale
            setCanvasDimensions canvas { width, height }
            ctx <- getContext2D canvas
            drawImageScale ctx image 0.0 0.0 width height
            url <- canvasToDataURL canvas
            push (ShowPng url)

    savePng :: Nut
    savePng =
      h "button"
        [ at "type" "button"
        , at "class" "btn save"
        , onE "click" (figEv <#> \s _ -> exportPng s)
        ]
        [ text_ "Save PNG" ]

    pngSheet :: String -> Nut
    pngSheet url =
      h "div" [ at "class" "modal" ]
        [ h "div" [ at "class" "sheet" ]
            [ h "img" [ at "class" "shot", at "src" url, at "alt" "Your character" ] []
            , h "p" [] [ text_ "On an iPad or iPhone, press and hold the picture to save it to Photos." ]
            , h "div" [ at "class" "row end" ]
                [ h "a" [ at "class" "btn save", at "download" "spronk.png", at "href" url ]
                    [ text_ "Download" ]
                , h "button" [ at "type" "button", at "class" "btn", on "click" (const (push ClosePng)) ]
                    [ text_ "Close" ]
                ]
            ]
        ]

  h "main" [ at "class" "app" ]
    [ h "div" [ at "class" "stage-wrap" ]
        [ stage
        , h "div" [ at "class" "row tools" ]
            [ button "btn" (\s -> s.mode == Draw) (push (SetMode Draw)) [ text_ "Draw" ]
            , button "btn" (\s -> s.mode == Turn) (push (SetMode Turn)) [ text_ "Turn" ]
            , button "btn" _.spinning (push ToggleSpin) [ text_ "Spin" ]
            , plain "btn" "Front" Front
            , plain "btn" "Back" Back
            ]
        ]
    , h "div" [ at "class" "panel" ]
        [ section "Pen"
            [ h "div" [ at "class" "row" ] (map (swatch "swatch" _.penColor SetPenColor) penColors)
            , h "div" [ at "class" "row" ]
                ( map widthButton penWidths
                    <> [ plain "btn" "Undo" Undo, plain "btn" "Clear" Clear ]
                )
            ]
        , section "Colours"
            [ uiEv <#~> \s ->
                h "div" []
                  [ h "div" [ at "class" "row" ]
                      [ pick s (SchemeSlot 1) "1" s.design.scheme.c1
                      , pick s (SchemeSlot 2) "2" s.design.scheme.c2
                      , pick s (SchemeSlot 3) "3" s.design.scheme.c3
                      ]
                  , schemeChoices s 1 _.c1
                  , schemeChoices s 2 _.c2
                  , schemeChoices s 3 _.c3
                  ]
            ]
        , section "Eyes"
            [ gallery allEyes _.design.eyes SetEyes StepEyes eyesThumb
                (\s -> pick s EyesTarget "" (paintOf s s.design.eyesPaint))
            , uiEv <#~> \s -> paintChoices s EyesTarget s.design.eyesPaint SetEyesPaint
            ]
        , section "Eyelids"
            [ gallery allLids _.design.lids SetLids StepLids lidsThumb
                ( \s ->
                    if s.design.lids == NoLids then blank
                    else pick s LidsTarget "" (paintOf s s.design.lidsPaint)
                )
            , uiEv <#~> \s ->
                if s.design.lids == NoLids then blank
                else paintChoices s LidsTarget s.design.lidsPaint SetLidsPaint
            ]
        , section "Mouth"
            [ gallery allMouths _.design.mouth SetMouth StepMouth mouthThumb
                ( \s ->
                    if s.design.mouth == NoMouth then blank
                    else pick s MouthTarget "" (paintOf s s.design.mouthPaint)
                )
            , uiEv <#~> \s ->
                if s.design.mouth == NoMouth then blank
                else paintChoices s MouthTarget s.design.mouthPaint SetMouthPaint
            ]
        , section "On top"
            [ gallery allToppers _.design.topper SetTopper StepTopper topperThumb
                ( \s ->
                    if s.design.topper == NoTopper then blank
                    else pick s TopperTarget "" (paintOf s s.design.topperPaint)
                )
            , uiEv <#~> \s ->
                if s.design.topper == NoTopper then blank
                else paintChoices s TopperTarget s.design.topperPaint SetTopperPaint
            ]
        , section "Sticking out"
            [ h "div" [ at "class" "gallery" ]
                ( map
                    ( \item ->
                        button "thumb" (\s -> any (\w -> w.kind == item) s.design.extras)
                          (push (ToggleExtra item))
                          [ toNut (extraThumb item) ]
                    )
                    allExtras
                    <> [ button "thumb" _.design.custom.on (push ToggleCustom) [ toNut customThumb ] ]
                )
            , uiEv <#~> \s ->
                h "div" [ at "class" "row worn" ]
                  ( map
                      ( \w ->
                          h "span" [ at "class" "worn-item" ]
                            [ text_ (extraName w.kind)
                            , pick s (ExtraTarget w.kind) "" (paintOf s w.paint)
                            ]
                      )
                      s.design.extras
                      <>
                        if s.design.custom.on then
                          [ h "span" [ at "class" "worn-item" ]
                              [ text_ "Your shape"
                              , pick s CustomTarget "" (paintOf s s.design.custom.paint)
                              ]
                          ]
                        else []
                  )
            , uiEv <#~> \s ->
                h "div" []
                  ( map
                      (\w -> paintChoices s (ExtraTarget w.kind) w.paint (SetExtraPaint w.kind))
                      s.design.extras
                      <> [ paintChoices s CustomTarget s.design.custom.paint SetCustomPaint ]
                  )
            , shaper
            ]
        , section "Picture"
            [ h "div" [ at "class" "row" ]
                [ h "label" [ at "class" "btn" ]
                    [ text_ "Choose picture"
                    , h "input"
                        [ at "type" "file"
                        , at "accept" "image/*"
                        , at "class" "file"
                        , on "change" choosePicture
                        ]
                        []
                    ]
                , plain "btn" "Remove" (SetTexture Nothing)
                ]
            ]
        , h "div" [ at "class" "row end" ]
            [ button "btn big" (const false) surprise [ text_ "Surprise!" ]
            , saveSvg
            , savePng
            ]
        ]
    , h "canvas" [ at "id" "export-canvas", at "style" "display:none" ] []
    , pngEv <#~> \s -> maybe blank pngSheet s.png
    ]
