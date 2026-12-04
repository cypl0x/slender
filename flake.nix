{
  description = "slender-mode: Lean 4 integration for Emacs";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

    # Reference sources for research. Pinned by flake.lock, never built.
    # Tag must match pkgs.lean4.version so that source reading matches the binary.
    ref-lean4 = { url = "github:leanprover/lean4/v4.35.0"; flake = false; };
    ref-vscode-lean4 = { url = "github:leanprover/vscode-lean4"; flake = false; };
    ref-lean4-mode = { url = "github:leanprover-community/lean4-mode"; flake = false; };
    ref-nael = { url = "git+https://codeberg.org/mekeor/nael"; flake = false; };
    ref-agda = { url = "github:agda/agda"; flake = false; };
    ref-idris-mode = { url = "github:idris-hackers/idris-mode"; flake = false; };
    ref-proof-general = { url = "github:ProofGeneral/PG"; flake = false; };
    ref-company-coq = { url = "github:cpitclaudel/company-coq"; flake = false; };

    # Doom Emacs and its modules, for testing the Doom module: `lake exe tasks doom-setup`.
    doomemacs = { url = "github:doomemacs/doomemacs"; flake = false; };
    doom-modules = { url = "github:doomemacs/modules"; flake = false; };
  };

  outputs = { self, nixpkgs, ... }@inputs:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
      lib = nixpkgs.lib;

      refNames = lib.filter (lib.hasPrefix "ref-") (lib.attrNames inputs);

      # The server has no Lake dependencies, so the build needs no network.
      slender = pkgs.stdenv.mkDerivation {
        pname = "slender";
        version = "0.1.0";
        src = lib.fileset.toSource {
          root = ./.;
          fileset = lib.fileset.unions [
            ./lakefile.lean
            ./Main.lean
            ./Tasks.lean
            ./Slender
          ];
        };
        nativeBuildInputs = [ pkgs.lean4 pkgs.makeWrapper ];
        buildPhase = ''
          export HOME=$TMPDIR
          lake build slender
        '';
        installPhase = ''
          install -Dm755 .lake/build/bin/slender $out/bin/slender
          wrapProgram $out/bin/slender \
            --set-default LEAN_SYSROOT ${pkgs.lean4} \
            --prefix PATH : ${pkgs.lean4}/bin
        '';
        # Lean's own runtime paths live in the binary and must stay.
        dontStrip = true;
        dontPatchELF = true;
      };

      slender-el = pkgs.emacsPackages.trivialBuild {
        pname = "slender";
        version = "0.1.0";
        src = ./lisp;
        # slender-input.el reads this table while it compiles.
        preInstall = ''
          mkdir -p $out/share/emacs/site-lisp
          cp abbreviations.json $out/share/emacs/site-lisp/
        '';
      };

      # Lean 4.35 expects leantar 0.1.20 in its prefix, nixpkgs ships 0.1.19, and Mathlib's
      # `lake exe cache get` then fails on every archive. Only for measuring on Mathlib.
      leantar = pkgs.stdenvNoCC.mkDerivation {
        pname = "leantar";
        version = "0.1.20";
        src = pkgs.fetchurl {
          url = "https://github.com/digama0/leangz/releases/download/v0.1.20/leantar-v0.1.20-x86_64-unknown-linux-musl.tar.gz";
          hash = "sha256-F4mHhzHvvW61ZRXb5RH3g2VH3v3iN89eSynnjq7a64Y=";
        };
        installPhase = "install -Dm755 leantar $out/bin/leantar";
      };
      # Lean finds its prefix from where its executable lies, so the executables are copied,
      # and the wrappers of nixpkgs, which name the original by path, are made again.
      lean-mathlib = pkgs.runCommand "lean4-mathlib" { nativeBuildInputs = [ pkgs.makeWrapper ]; } ''
        mkdir -p $out/bin
        for f in ${pkgs.lean4}/*; do [ "$(basename $f)" = bin ] || ln -s $f $out/; done
        cp -r ${pkgs.lean4}/bin/. $out/bin/
        chmod -R u+w $out/bin
        for w in $out/bin/.*-wrapped; do
          n=$(basename $w); n=''${n#.}; n=''${n%-wrapped}
          rm $out/bin/$n
          makeWrapper $w $out/bin/$n --prefix PATH : ${pkgs.cadical}/bin
        done
        cp -f ${leantar}/bin/leantar $out/bin/leantar
      '';
    in
    {
      packages.${system} = {
        default = slender;
        inherit slender slender-el lean-mathlib;
        # Doom with its modules where it looks for them, as its own git submodule would put them.
        doom = pkgs.runCommand "doom-emacs" { } ''
          cp -r ${inputs.doomemacs} $out
          chmod -R u+w $out
          rm -rf $out/sources/doom+
          cp -r ${inputs.doom-modules} $out/sources/doom+
        '';
        refs = pkgs.linkFarm "slender-refs"
          (map (name: { name = lib.removePrefix "ref-" name; path = inputs.${name}; }) refNames);
      };

      # For a Mathlib project: `nix develop .#mathlib`, then `lake exe cache get`.
      devShells.${system} = {
        # For a Mathlib project: `nix develop .#mathlib`, then `lake exe cache get`.
        mathlib = pkgs.mkShell { packages = [ lean-mathlib ]; };

        default = pkgs.mkShell {
          packages = [
            pkgs.lean4
            # Real-frame verification: headless compositor, key injection, screenshots.
            pkgs.cage
            pkgs.wtype
            pkgs.grim
            # The manual.
            pkgs.texinfo
            # Screenshots and the tour: the theme they are shown in, and what makes a film.
            pkgs.gifsicle
            pkgs.ffmpeg-headless
          ];
          SLENDER_DOOM_THEMES = pkgs.emacsPackages.doom-themes;
          # The font of the pictures and of the test Doom, on any machine.
          FONTCONFIG_FILE = pkgs.makeFontsConf {
            fontDirectories = [ pkgs.maple-mono.NF pkgs.dejavu_fonts pkgs.nerd-fonts.symbols-only ];
          };
        };
      };
    };
}
