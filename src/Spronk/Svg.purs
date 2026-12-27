-- | A tiny pure SVG tree. The same tree is rendered two ways: into Deku nodes
-- | for the live view, and into a string for the exported .svg file.
module Spronk.Svg
  ( Svg
  , Attr
  , el
  , attr
  , (=:)
  , n
  , render
  , toNut
  ) where

import Prelude

import Data.Array (null)
import Data.Foldable (foldMap)
import Data.Number.Format (fixed, toStringWith)
import Data.String (Pattern(..), Replacement(..), replaceAll)
import Data.Tuple (Tuple(..))
import Deku.Attribute (prop', unsafeAttribute)
import Deku.Control (elementify2)
import Deku.Core (Nut)

type Attr = Tuple String String

data Svg = Svg String (Array Attr) (Array Svg)

el :: String -> Array Attr -> Array Svg -> Svg
el = Svg

attr :: String -> String -> Attr
attr = Tuple

infix 6 attr as =:

-- | Format a coordinate with one decimal place.
n :: Number -> String
n = toStringWith (fixed 1)

escape :: String -> String
escape =
  replaceAll (Pattern "\"") (Replacement "&quot;")
    <<< replaceAll (Pattern "<") (Replacement "&lt;")
    <<< replaceAll (Pattern "&") (Replacement "&amp;")

render :: Svg -> String
render (Svg tag attrs kids) =
  "<" <> tag <> foldMap renderAttr attrs <>
    if null kids then "/>"
    else ">" <> foldMap render kids <> "</" <> tag <> ">"
  where
  renderAttr (Tuple k v) = " " <> k <> "=\"" <> escape v <> "\""

toNut :: Svg -> Nut
toNut (Svg tag attrs kids) =
  elementify2 tag (map toAttr attrs) (map toNut kids)
  where
  toAttr (Tuple key v) = pure (unsafeAttribute { key, value: prop' v })
