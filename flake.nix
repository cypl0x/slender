{
  description = "slender-mode: Lean 4 integration for Emacs";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

    # Lean alone comes from here: nixos-unstable is behind, and this revision of nixpkgs has
    # Lean 4.37.1 prebuilt in cache.nixos.org for Linux; for Apple silicon see `lean4` below.
    # Drop the input once the channel has caught up.
    nixpkgs-lean.url = "github:NixOS/nixpkgs/623fa923d2dd99177c30c5e256ca54cceb82f32e";

    # The last channel with Emacs 30, the oldest series slender supports.
    nixpkgs-emacs30.url = "github:NixOS/nixpkgs/nixos-25.11";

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

  outputs = { nixpkgs, ... }@inputs:
    let
      inherit (nixpkgs) lib;

      # The version of slender has one source, the header of the package.
      version = lib.head (builtins.match ".*\n;; Version: ([0-9.]+)\n.*"
        (builtins.readFile ./lisp/slender.el));

      refNames = lib.filter (lib.hasPrefix "ref-") (lib.attrNames inputs);

      # Lean as its developers release it, by system: the archive's name and its SHA-256 sum.
      officialLean = {
        x86_64-linux = [ "linux" "dd354d8f12414de3ca9c53290c70c38f4272bd6d6c9b659da24fd3438873bea1" ];
        aarch64-linux = [ "linux_aarch64" "58a922df91f3ffb084639f0cacc2cf370716c520a41d26c2a4da7e22fc31078f" ];
        aarch64-darwin = [ "darwin_aarch64" "0df6123af7fc756bd9f5688afebf700f1bf6412d997e581b27e341afb45c8a75" ];
      };

      perSystem = system: official:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          inherit (pkgs.stdenv.hostPlatform) isLinux isDarwin;

          # cache.nixos.org has no Lean 4.37 for Apple silicon, because a few of Lean's own tests
          # fail there. The one without those tests is in vellumory.cachix.org. It is found there
          # only while this is the same derivation as in the flake of vellumory.
          lean4 =
            let lean = inputs.nixpkgs-lean.legacyPackages.${system}.lean4;
            in if isDarwin then lean.overrideAttrs (_: { doCheck = false; }) else lean;

          # What elan installs. A released server is built with it, because official builds of Lean
          # read no .olean file written by another build. Nothing in it is patched, so NixOS needs
          # nix-ld to run it.
          lean4-official = pkgs.runCommand "lean4-official-${lean4.version}"
            {
              nativeBuildInputs = [ pkgs.zstd ];
              src = pkgs.fetchurl {
                url = "https://github.com/leanprover/lean4/releases/download/v${lean4.version}/lean-${lean4.version}-${lib.head official}.tar.zst";
                sha256 = lib.last official;
              };
            } ''
            mkdir $out
            tar --zstd -xf $src -C $out --strip-components=1
          '';

          # The server has no Lake dependencies, so the build needs no network.
          slender-server = pkgs.stdenv.mkDerivation {
            pname = "slender-server";
            inherit version;
            src = lib.fileset.toSource {
              root = ./.;
              fileset = lib.fileset.unions [
                ./lakefile.lean
                ./Main.lean
                ./Tasks.lean
                ./Slender
              ];
            };
            nativeBuildInputs = [ lean4 ];
            buildPhase = ''
              export HOME=$TMPDIR
              lake build slender
            '';
            installPhase = ''
              install -Dm755 .lake/build/bin/slender $out/bin/slender
            '';
            # Lean's own runtime paths live in the binary and must stay.
            dontStrip = true;
            dontPatchELF = true;
          };

          # With its Lean, and with its commit for `slender version`. A package of its own, so
          # that a commit that does not touch the server does not build it again.
          slender = pkgs.runCommand "slender-${version}" {
            pname = "slender";
            inherit version;
            nativeBuildInputs = [ pkgs.makeWrapper ];
            passthru = { inherit lean4; };
          } ''
            makeWrapper ${slender-server}/bin/slender $out/bin/slender \
              --set-default LEAN_SYSROOT ${lean4} \
              --prefix PATH : ${lean4}/bin \
              --set SLENDER_BUILD "${slender-server}/bin/slender ${inputs.self.shortRev or inputs.self.dirtyShortRev or "unknown"}"
          '';

          slender-el = pkgs.emacsPackages.trivialBuild {
            pname = "slender";
            inherit version;
            src = ./lisp;
            # slender-input.el reads this table while it compiles.
            preInstall = ''
              mkdir -p $out/share/emacs/site-lisp
              cp abbreviations.json $out/share/emacs/site-lisp/
            '';
          };

          # What `lake exe tasks check` runs beside Lean and Emacs: the manual, and the linters of
          # the workflows and of this file.
          checkTools = [ pkgs.texinfo pkgs.actionlint pkgs.zizmor pkgs.statix pkgs.deadnix ];

          tools = checkTools ++ lib.optionals isLinux [
            # Real-frame verification: headless compositor, key injection, screenshots.
            pkgs.cage
            pkgs.wtype
            pkgs.grim
          ] ++ [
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
          packages = {
            default = slender;
            inherit slender slender-el lean4-official;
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

          devShells = {
            default = pkgs.mkShell ({ packages = [ lean4 ] ++ tools; } // shellEnv);
            # The official toolchain through elan, for Mathlib: Lean refuses .olean files written by
            # another build of Lean, and Mathlib's prebuilt files come from the official one.
            mathlib = pkgs.mkShell ({ packages = [ pkgs.elan ] ++ tools; } // shellEnv);
            # For CI, which has no Emacs of its own: `lake exe tasks check`.
            # It repeats what concerns Emacs with the oldest one supported.
            ci = pkgs.mkShell {
              packages = [ lean4 pkgs.emacs-nox ] ++ checkTools;
              SLENDER_OLDEST_EMACS = lib.getExe' inputs.nixpkgs-emacs30.legacyPackages.${system}.emacs30-nox "emacs";
            };
            # For the archives of a release: `lake exe tasks archive`, in a clean checkout. No C
            # compiler: the official Lean links with its own, against an old glibc.
            release = pkgs.mkShellNoCC {
              packages = [ lean4-official pkgs.emacs-nox pkgs.gnutar pkgs.xz pkgs.coreutils ]
                ++ lib.optional isLinux pkgs.binutils-unwrapped;
            };
          };
        };

      all = lib.mapAttrs perSystem officialLean;
    in
    {
      packages = lib.mapAttrs (_: s: s.packages) all;
      devShells = lib.mapAttrs (_: s: s.devShells) all;
    };
}
