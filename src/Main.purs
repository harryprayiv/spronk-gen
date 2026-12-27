module Main (main) where

import Prelude

import Deku.Toplevel (runInBody)
import Effect (Effect)
import Spronk.View (app)

main :: Effect Unit
main = runInBody app
