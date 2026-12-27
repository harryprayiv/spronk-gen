# spronk-gen

A touch friendly character maker. The figure is a sphere on a truncated cone. You pick a colour, eyes, a mouth and something for the top of the head, then draw on the figure. Drawn lines are stored in surface coordinates (longitude and latitude on the head, angle and height on the body), so turning the figure carries the drawing around the shape and hides it when it reaches the back.

Everything is PureScript with Deku and Hyrule. There are no JavaScript source files in this repository and no backend. The build output is a static folder.


# Randomly Generated Spronkis

![Spronki 01](public/spronk01.png)
![Spronki 02](public/spronk02.png)
![Spronki 03](public/spronk03.png)
![Spronki 04](public/spronk04.png)


## Layout

`src/Main.purs` mounts the app. `src/Spronk/Svg.purs` is a small pure SVG tree with two renderers, one to Deku nodes for the live view and one to a string for the exported file. `src/Spronk/Geometry.purs` holds the projection between screen points and surface points. `src/Spronk/Parts.purs` is the catalogue of eyes, mouths, toppers and colours. `src/Spronk/Model.purs` holds the state, the actions and the pure update function. `src/Spronk/Render.purs` turns a design into SVG. `src/Spronk/View.purs` is the Deku interface. `public/` holds the static page, the stylesheet, the web manifest and the icons.

## Build and run with Nix

The flake only sees files that git tracks, so run `git init` and `git add -A` first.

`nix build` produces `result/` containing `index.html`, `app.js`, the stylesheet, the manifest and the icons. `nix run` builds the same folder and serves it with darkhttpd on port 8080 on every network interface. Set `PORT` to use another port.

The Nix build reads `spago.lock`, fetches each registry tarball as a fixed-output derivation checked against the sha256 in the lock, compiles with `purs` from purescript-overlay and bundles with esbuild from nixpkgs. It does not use spago or npm.

## Development

`nix develop` gives a shell with purs, spago, purs-tidy, purescript-language-server, esbuild and darkhttpd. Inside it, `spago bundle` writes `public/app.js` and `darkhttpd public --port 8080` serves the folder. After changing dependencies in `spago.yaml`, run `spago build` so that `spago.lock` is rewritten, then `git add spago.lock`.

## Adding parts

Add a constructor to `Eyes`, `Mouth` or `Topper` in `src/Spronk/Parts.purs`, add it to the matching `all...` array, and add a case to the drawing function. The compiler reports every place that needs the new case. Eyes and mouths are drawn around the face centre at the origin. Toppers are drawn around the top of the head at the origin and return a `back` list drawn behind the head and a `front` list drawn over it.

## Known limits

The face slides and squashes when the figure turns, which is an approximation. Toppers do not turn. There is no service worker yet, so the installed home screen app still needs the server to be reachable. Drawings are not saved between visits.
