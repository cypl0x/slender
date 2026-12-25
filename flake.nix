{
  description = "slender-mode: Lean 4 integration for Emacs";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

    # Lean alone comes from here: nixos-unstable is behind, and this revision of nixpkgs has
    # Lean 4.37.1 prebuilt in cache.nixos.org. Drop the input once the channel has caught up.
    nixpkgs-lean.url = "github:NixOS/nixpkgs/623fa923d2dd99177c30c5e256ca54cceb82f32e";

    # Reference sources for research. Pinned by flake.lock, never built.
    # Tag must match lean4.version so that source reading matches the binary.
    ref-lean4 = { url = "github:leanprover/lean4/v4.37.1"; flake = false; };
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
      lean4 = inputs.nixpkgs-lean.legacyPackages.${system}.lean4;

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
        nativeBuildInputs = [ lean4 pkgs.makeWrapper ];
        buildPhase = ''
          export HOME=$TMPDIR
          lake build slender
        '';
        installPhase = ''
          install -Dm755 .lake/build/bin/slender $out/bin/slender
          wrapProgram $out/bin/slender \
            --set-default LEAN_SYSROOT ${lean4} \
            --prefix PATH : ${lean4}/bin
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

      tools = [
        # Real-frame verification: headless compositor, key injection, screenshots.
        pkgs.cage
        pkgs.wtype
        pkgs.grim
        # The manual.
        pkgs.texinfo
        # Screenshots and the tour: the theme they are shown in, and what makes a film.
        pkgs.gifsicle
        pkgs.ffmpeg-headless
        # The social preview: doc/social.svg to a PNG.
        pkgs.librsvg
        # The spell checker of the `prose` scenario, with its dictionary on DICPATH.
        pkgs.hunspell
      ];
      shellEnv = {
        DICPATH = "${pkgs.hunspellDicts.en_US}/share/hunspell";
        SLENDER_DOOM_THEMES = pkgs.emacsPackages.doom-themes;
        # The font of the pictures and of the test Doom, on any machine.
        FONTCONFIG_FILE = pkgs.makeFontsConf {
          fontDirectories = [ pkgs.maple-mono.NF pkgs.dejavu_fonts pkgs.nerd-fonts.symbols-only ];
        };
      };
    in
    {
      packages.${system} = {
        default = slender;
        inherit slender slender-el;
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

      devShells.${system} = {
        default = pkgs.mkShell ({ packages = [ lean4 ] ++ tools; } // shellEnv);
        # The official toolchain through elan, for Mathlib: Lean refuses .olean files written by
        # another build of Lean, and Mathlib's prebuilt files come from the official one.
        mathlib = pkgs.mkShell ({ packages = [ pkgs.elan ] ++ tools; } // shellEnv);
        # For CI, which has no Emacs of its own: `lake exe tasks check`.
        ci = pkgs.mkShell { packages = [ lean4 pkgs.emacs-nox pkgs.texinfo ]; };
      };
    };
}
