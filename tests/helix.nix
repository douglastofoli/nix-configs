# Run with nix eval --impure --file tests/helix.nix
let
  flake = builtins.getFlake (toString ../.);
  system = builtins.currentSystem;
  package = flake.packages.${system}.helix;
  app = flake.apps.${system}.helix;
  languages = (import ../modules/editors/helix/_languages.nix).language;
  formatterFor =
    name: (builtins.head (builtins.filter (lang: lang.name == name) languages)).formatter;
in
assert app.type == "app";
assert app.program == "${package}/bin/hx";
assert
  package.passthru ? configHome && package.passthru ? languagesToml && package.passthru ? runtime;
# Let Helix supply file patterns and keep EEx independent of HEEx formatting.
assert builtins.all (lang: !(lang ? file-types)) languages;
assert builtins.all (lang: lang.name != "eex" || !(lang.auto-format or false)) languages;
assert formatterFor "elixir" == formatterFor "heex";
assert builtins.elem "%{buffer_name}" (formatterFor "elixir").args;
true
