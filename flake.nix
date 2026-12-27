{
  description = "spronk-gen: a touch friendly character maker written in PureScript with Deku";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    purescript-overlay = {
      url = "github:thomashoneyman/purescript-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    { self, nixpkgs, purescript-overlay }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];

      perSystem =
        f:
        nixpkgs.lib.genAttrs systems (
          system:
          f (
            import nixpkgs {
              inherit system;
              overlays = [ purescript-overlay.overlays.default ];
            }
          )
        );

      # spago.lock is JSON. Every dependency is a registry package pinned by
      # version and sha256, so each one becomes a fixed-output fetch and the
      # build needs neither spago nor network access.
      lock = builtins.fromJSON (builtins.readFile ./spago.lock);

      registryTarballs =
        pkgs:
        nixpkgs.lib.mapAttrsToList (
          name: p:
          assert p.type == "registry";
          pkgs.fetchurl {
            name = "${name}-${p.version}.tar.gz";
            url = "https://packages.registry.purescript.org/${name}/${p.version}.tar.gz";
            hash = p.integrity;
          }
        ) lock.packages;

      site =
        pkgs:
        pkgs.stdenvNoCC.mkDerivation {
          pname = "spronk-gen";
          version = "0.1.0";

          src = nixpkgs.lib.fileset.toSource {
            root = ./.;
            fileset = nixpkgs.lib.fileset.unions [
              ./src
              ./public
            ];
          };

          nativeBuildInputs = [
            pkgs.purs
            pkgs.esbuild
          ];

          buildPhase = ''
            runHook preBuild
            mkdir deps
            for tarball in ${toString (registryTarballs pkgs)}; do
              tar -xzf "$tarball" -C deps
            done
            purs compile 'deps/*/src/**/*.purs' 'src/**/*.purs'
            echo 'import { main } from "./output/Main/index.js"; main();' > entry.js
            esbuild entry.js --bundle --minify --format=iife --outfile=app.js
            runHook postBuild
          '';

          installPhase = ''
            runHook preInstall
            mkdir -p $out
            cp -r public/. $out/
            cp app.js $out/app.js
            runHook postInstall
          '';
        };
    in
    {
      packages = perSystem (pkgs: {
        default = site pkgs;
      });

      apps = perSystem (pkgs: {
        default = {
          type = "app";
          program = nixpkgs.lib.getExe (
            pkgs.writeShellApplication {
              name = "spronk-serve";
              runtimeInputs = [ pkgs.darkhttpd ];
              text = ''
                exec darkhttpd ${site pkgs} --port "''${PORT:-8080}"
              '';
            }
          );
        };
      });

      devShells = perSystem (pkgs: {
        default = pkgs.mkShell {
          packages = [
            pkgs.purs
            pkgs.spago-unstable
            pkgs.purs-tidy
            pkgs.purescript-language-server
            pkgs.esbuild
            pkgs.darkhttpd
          ];
        };
      });
    };
}
