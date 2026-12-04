# SPDX-License-Identifier: MIT
{
  description = "A Lean project pinned to Lean 4.30, for slender's tests";
  # A nixpkgs whose lean4 is 4.30.0, so `nix develop` here gives this project's Lean.
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/8ce4ef6cb6f871616146b9fe26d2a5ae594e94fe";
  outputs = { self, nixpkgs }:
    let pkgs = nixpkgs.legacyPackages.x86_64-linux;
    in { devShells.x86_64-linux.default = pkgs.mkShell { packages = [ pkgs.lean4 ]; }; };
}
