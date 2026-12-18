{
  description = "Emacs bindings for gitoxide";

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
            devShell.extraPackages = [
              pkgs.emacs
              pkgs.git
            ];
          };

          # The Elisp package and its dynamic module in one MELPA package.
          # The module is a separate cargo build, so postPatch pins its store
          # path in `gitoxide-core-module-file`.
          nagy.emacs = {
            enable = true;
            src = ./.;
            name = "gitoxide";
            checkInputs = [
              pkgs.git
              pkgs.writableTmpDirAsHomeHook
            ];
            postPatch = ''
              substituteInPlace gitoxide-core.el \
                --replace-fail "@GITOXIDE_MODULE@" \
                  "${config.packages.gitoxide-module}/lib/libgitoxide_module.so"
            '';
            tests.byteCompile = true;
          };

          packages.default = config.packages.gitoxide;
          devShells.default = config.devShells.rust;
        };
    };
}
