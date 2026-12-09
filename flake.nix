{
  description = "Agents with Tracked Capabilities";

  inputs = {
    flake-parts.url = "github:hercules-ci/flake-parts";
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  };

  outputs =
    inputs@{ flake-parts, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      imports = [
        # To import an internal flake module: ./other.nix
        # To import an external flake module:
        #   1. Add foo to inputs
        #   2. Add foo as a parameter to the outputs function
        #   3. Add here: foo.flakeModule

      ];
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "aarch64-darwin"
        "x86_64-darwin"
      ];
      perSystem =
        {
          config,
          self',
          inputs',
          pkgs,
          system,
          ...
        }:
        {
          # Per-system attributes can be defined here. The self' and inputs'
          # module parameters provide easy access to attributes of the same
          # system.

          # atc with no bundled tools
          packages.atc = pkgs.callPackage ./distributions/nix/package.nix { };
          # atc with agy and claude-code (unfree)
          packages.atcFull = pkgs.callPackage ./distributions/nix/package.nix {
            enableAgy = true;
            enableClaudeCode = true;
          };
          packages.default = self'.packages.atc;

          devShells.default = pkgs.mkShell {
            inputsFrom = [ self'.packages.default ];
          };
        };
      flake = {
        # The usual flake attributes can be defined here, including system-
        # agnostic ones like nixosModule and system-enumerating ones, although
        # those are more easily expressed in perSystem.
        overlays.default = final: prev: {
          atc = final.callPackage ./distributions/nix/package.nix { };
        };
      };
    };
}
