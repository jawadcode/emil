{
  description = "A pascal compiler, named after the legend Niklaus Emil Wirth";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";
    flake-utils.url = "github:numtide/flake-utils";
    rust-overlay = {
      url = "github:oxalica/rust-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    crane.url = "github:ipetkov/crane";
  };

  outputs = { self, nixpkgs, flake-utils, rust-overlay, crane, ... }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        overlays = [ (import rust-overlay) ];
        pkgs = import nixpkgs { inherit system overlays; };
        # inherit (pkgs) lib;

        craneLib =
          (crane.mkLib pkgs).overrideToolchain
            (pkgs.rust-bin.stable.latest.default.override
              { extensions = [ "rust-src" "rust-analyzer" "llvm-tools" ]; });

        commonArgs = {
          src = craneLib.cleanCargoSource ./.;
          strictDeps = true;
          nativeBuildInputs = [ ];
          buildInputs = with pkgs; [ llvmPackages_23.llvm llvmPackages_23.clang libxml2 libffi ];
          LLVM_SYS_231_PREFIX = "${pkgs.llvmPackages_23.llvm.dev}";
        };

        emil-crate = craneLib.buildPackage (commonArgs // {
          cargoArtifacts = craneLib.buildDepsOnly commonArgs;
        });
      in
      {
        checks = { emil-crate = emil-crate; };
        packages.default = emil-crate;
        apps.default = flake-utils.lib.mkApp { drv = emil-crate; };
        devShells =
          let
            devShellOpts = {
              checks = self.checks.${system};
              packages = with pkgs; [
                taplo
                lldb
                pasfmt
                jq
                (pkgs.writeShellApplication {
                  name = "cargo-errors";
                  runtimeInputs = [ pkgs.jq ];
                  text = ''
                    cargo check --message-format=json | jq -r '
                      select(.reason == "compiler-message" and .message.level == "error")
                      | .message.rendered
                    '
                  '';
                })
                llvmPackages_23.llvm
                llvmPackages_23.clang-tools
                libxml2
                libffi
              ];
              LLVM_SYS_231_PREFIX = "${pkgs.llvmPackages_23.llvm.dev}";
            };

            emilDevShell =
              (if pkgs.stdenv.targetPlatform.isDarwin
              then craneLib.devShell
              else
                craneLib.devShell.override {
                  mkShell = pkgs.mkShell.override {
                    stdenv = pkgs.stdenvAdapters.useWildLinker pkgs.stdenv;
                  };
                }) devShellOpts;
          in
          {
            emil = emilDevShell;
            latex = pkgs.mkShell {
              buildInputs = with pkgs; [
                (iosevka-bin.override { variant = "SS07"; })
                (texliveFull.withPackages (ps: [ ps.plex ps.naive-ebnf ]))
                texlab
              ];
            };

            default = emilDevShell;
          };
      });
}
