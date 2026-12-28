{ ... }:

let
  mkHelix = import ./_package.nix;
  packages = pkgs: [ (mkHelix pkgs) ];
in
{
  perSystem =
    { pkgs, ... }:
    let
      helix-pkg = mkHelix pkgs;
    in
    {
      packages.helix = helix-pkg;

      apps.helix = {
        type = "app";
        program = "${helix-pkg}/bin/hx";
      };
    };

  flake.modules.nixos.helix =
    { pkgs, ... }:
    {
      environment.systemPackages = packages pkgs;
    };

  flake.modules.homeManager.helix =
    { pkgs, ... }:
    {
      home.packages = packages pkgs;
    };

  flake.modules.darwin.helix =
    { pkgs, ... }:
    {
      environment.systemPackages = packages pkgs;
    };
}
