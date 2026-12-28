pkgs:
let
  lib = pkgs.lib;
  tomlFormat = pkgs.formats.toml { };
  elixir = pkgs.beamPackages.elixir;

  configToml = tomlFormat.generate "helix-config.toml" (import ./_config.nix);
  languagesToml = tomlFormat.generate "helix-languages.toml" (import ./_languages.nix);

  # Helix reads its configuration from $XDG_CONFIG_HOME/helix. Link the
  # packaged runtime beside it so grammar lookup still succeeds.
  configHome = pkgs.runCommand "helix-config-home" { } ''
    mkdir -p $out/helix
    ln -s ${configToml} $out/helix/config.toml
    ln -s ${languagesToml} $out/helix/languages.toml
    ln -s ${pkgs.helix.runtime} $out/helix/runtime
  '';

  # Restore the caller environment so wrapping Helix does not hide
  # optional user config under $XDG_CONFIG_HOME.
  mkLspWrapper =
    name: pkg:
    pkgs.runCommand "${name}-for-helix"
      {
        nativeBuildInputs = [ pkgs.makeWrapper ];
      }
      ''
        mkdir -p $out/bin
        makeWrapper ${lib.getExe pkg} $out/bin/${name} \
          --run 'if [ -n "''${HELIX_XDG_CONFIG_HOME_WAS_SET:-}" ]; then export XDG_CONFIG_HOME="$HELIX_ORIGINAL_XDG_CONFIG_HOME"; else unset XDG_CONFIG_HOME; fi'
      '';

  # Expert stores engine builds under the user cache dir derived from
  # XDG base directories. Restore the caller environment so wrapping
  # Helix does not hide optional user config under $XDG_CONFIG_HOME.
  expert = mkLspWrapper "expert" pkgs.beamPackages.expert;
  # nil and nixd evaluate Nix, which reads user settings from
  # $XDG_CONFIG_HOME/nix when XDG base directories are enabled.
  nil = mkLspWrapper "nil" pkgs.nil;
  nixd = mkLspWrapper "nixd" pkgs.nixd;
  # sqls reads $XDG_CONFIG_HOME/sqls/config.yml.
  sqls = mkLspWrapper "sqls" pkgs.sqls;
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
          expert
          elixir
          nil
          nixd
          pkgs.nixfmt
          pkgs.graphql-language-service-cli
          pkgs.prettier
          sqls
          pkgs.sleek
        ]
      }
  '';

  inherit (pkgs.helix) meta;

  passthru = {
    inherit languagesToml configHome;
    runtime = pkgs.helix.runtime;
  };
}
