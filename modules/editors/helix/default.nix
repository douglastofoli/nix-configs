{ ... }:

let
  mkHelix =
    pkgs:
    let
      lib = pkgs.lib;
      tomlFormat = pkgs.formats.toml { };
      elixir = pkgs.beamPackages.elixir;

      configToml = tomlFormat.generate "helix-config.toml" {
        theme = "dracula";
      };

      languagesToml = tomlFormat.generate "helix-languages.toml" {
        language-server.elixir-ls.command = "elixir-ls";

        language = [
          {
            name = "elixir";
            file-types = [
              "ex"
              "exs"
            ];
            language-servers = [ "elixir-ls" ];
            auto-format = true;
            formatter = {
              command = "mix";
              args = [
                "format"
                "--stdin-filename"
                "%{buffer_name}"
                "-"
              ];
            };
          }
          {
            name = "heex";
            file-types = [ "heex" ];
            language-servers = [ "elixir-ls" ];
            auto-format = true;
            formatter = {
              command = "mix";
              args = [
                "format"
                "--stdin-filename"
                "%{buffer_name}"
                "-"
              ];
            };
          }
        ];
      };

      # Helix reads its configuration from $XDG_CONFIG_HOME/helix. Link the
      # packaged runtime beside it so grammar lookup still succeeds.
      configHome = pkgs.runCommand "helix-config-home" { } ''
        mkdir -p $out/helix
        ln -s ${configToml} $out/helix/config.toml
        ln -s ${languagesToml} $out/helix/languages.toml
        ln -s ${pkgs.helix.runtime} $out/helix/runtime
      '';

      # elixir-ls reads optional setup from $XDG_CONFIG_HOME/elixir_ls.
      # Restore the caller environment so wrapping Helix does not hide it.
      elixirLs = pkgs.runCommand "elixir-ls-for-helix" {
        nativeBuildInputs = [ pkgs.makeWrapper ];
      } ''
        mkdir -p $out/bin
        makeWrapper ${lib.getExe pkgs.elixir-ls} $out/bin/elixir-ls \
          --run 'if [ -n "''${HELIX_XDG_CONFIG_HOME_WAS_SET:-}" ]; then export XDG_CONFIG_HOME="$HELIX_ORIGINAL_XDG_CONFIG_HOME"; else unset XDG_CONFIG_HOME; fi'
      '';
    in
    pkgs.symlinkJoin {
      name = "helix-${pkgs.helix.version}";
      paths = [ pkgs.helix ];
      nativeBuildInputs = [ pkgs.makeWrapper ];
      postBuild = ''
        wrapProgram $out/bin/hx \
          --run 'if [ -n "''${XDG_CONFIG_HOME+x}" ]; then export HELIX_ORIGINAL_XDG_CONFIG_HOME="$XDG_CONFIG_HOME"; export HELIX_XDG_CONFIG_HOME_WAS_SET=1; else unset HELIX_ORIGINAL_XDG_CONFIG_HOME; unset HELIX_XDG_CONFIG_HOME_WAS_SET; fi' \
          --set XDG_CONFIG_HOME "${configHome}" \
          --suffix PATH : ${
            lib.makeBinPath [
              elixirLs
              elixir
            ]
          }
      '';

      inherit (pkgs.helix) meta;

      passthru = {
        inherit languagesToml configHome;
        runtime = pkgs.helix.runtime;
      };
    };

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
