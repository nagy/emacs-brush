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
    emacs-list-mode = {
      url = "github:nagy/emacs-list-mode";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.common.follows = "common";
    };
  };

  outputs =
    inputs@{
      flake-parts,
      crane,
      common,
      treefmt-nix,
      emacs-list-mode,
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
            packageRequires = [
              config.packages.brush-module
              emacs-list-mode.packages.${pkgs.stdenv.hostPlatform.system}.default
            ];
            # brush-evil.el requires evil and its suite runs with it, but the
            # installed package does not depend on evil.
            buildRequires = [ pkgs.emacsPackages.evil ];
            checkInputs = [ pkgs.coreutils ];
            tests.byteCompile = true;
            # package-lint reads an online ELPA, which knows no list-mode
            # entry, so stub the package that the flake input supplies.
            lint.extraEval = [
              ''
                (advice-add 'package-initialize :after
                            (lambda ()
                              (require 'lisp-mnt)
                              (let* ((header
                                      (with-temp-buffer
                                        (insert-file-contents "brush.el")
                                        (lm-header "package-requires")))
                                     (version
                                      (version-to-list
                                       (cadr (assq 'list-mode
                                                   (read header))))))
                                (setq package-archive-contents
                                      (cons (cons 'list-mode
                                                  (list (package-desc-create
                                                         :name 'list-mode
                                                         :version version
                                                         :summary "Tables"
                                                         :kind 'tar)))
                                            package-archive-contents)))))
              ''
            ];
          };

          packages.default = config.packages.brush;
          devShells.default = config.devShells.rust;
        };
    };
}
