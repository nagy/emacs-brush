{
  description = "Drive brush shell sessions from Emacs";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts";
    crane.url = "github:ipetkov/crane";
    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # House Rust and Emacs build parts: crane wiring, the melpaBuild/ERT/lint
    # harness and the formatter settings live there.
    common.url = "github:nagy/common";
  };

  outputs =
    inputs@{
      flake-parts,
      crane,
      common,
      treefmt-nix,
      ...
    }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      imports = [
        treefmt-nix.flakeModule
        common.flakeModules.treefmt
        common.flakeModules.rust
        common.flakeModules.emacs
      ];

      systems = [ "x86_64-linux" ];

      perSystem =
        {
          pkgs,
          config,
          ...
        }:
        {
          nagy.rust = {
            enable = true;
            src = ./.;
            craneLib = crane.mkLib pkgs;
            # The suite runs in checks.default, so the package build skips it.
            testInPackage = false;
            # The crate is a cdylib, not an application.
            app = false;
            # Emacs's `require' looks for a native module named `brush-core.so'
            # on `load-path'; the module init provides the `brush-core' feature.
            postInstall = ''
              install -Dm755 "$out/lib/libbrush_module.so" \
                "$out/share/emacs/site-lisp/brush-core.so"
              rm -f "$out/lib/libbrush_module.so"
              rmdir "$out/lib" 2>/dev/null || true
            '';
            devShell.extraPackages = [
              pkgs.emacs
            ];
          };

          # The Elisp package requires the native `brush-core' module. The
          # module package is a dependency so Nix puts it on the load path for
          # byte-compilation, ERT, the dev shell and Nix users; outside Nix,
          # users place `brush-core.so' on their load path themselves.
          nagy.emacs = {
            enable = true;
            src = ./.;
            name = "brush";
            packageRequires = [ config.packages.brush-module ];
            checkInputs = [ pkgs.coreutils ];
            tests.byteCompile = true;
          };

          packages.default = config.packages.brush;
          devShells.default = config.devShells.rust;
        };
    };
}
