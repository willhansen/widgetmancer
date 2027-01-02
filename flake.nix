{
  description = "Widgetmancer dev shell";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    rust-overlay.url = "github:oxalica/rust-overlay";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs =
    {
      nixpkgs,
      rust-overlay,
      flake-utils,
      ...
    }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        overlays = [ (import rust-overlay) ];
        pkgs = import nixpkgs { inherit system overlays; };
        rust = pkgs.rust-bin.nightly."2026-09-22".default.override {
          extensions = [ "llvm-tools-preview" ];
        };
      in
      {
        devShells.default = pkgs.mkShell {
          buildInputs = [
            rust
            pkgs.rust-analyzer
            pkgs.bacon
            pkgs.cargo-flamegraph
            pkgs.cargo-profiler
            pkgs.cargo-nextest
            pkgs.cargo-limit
            pkgs.cargo-llvm-cov
            pkgs.uftrace
            pkgs.python3
            pkgs.ripgrep
            pkgs.fontconfig
            pkgs.gawk
          ];
        };
      }
    );
}
