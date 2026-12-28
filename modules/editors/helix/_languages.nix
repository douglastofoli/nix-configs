let
  mixFormatter = {
    command = "sh";
    args = [
      "-c"
      ''
        set -e
        # Helix runs in the document directory but supplies an editor-relative name.
        dir="$PWD"
        file="$dir/''${1##*/}"
        # Subdirectory formatters can depend on plugins from the enclosing project.
        formatter_dir=
        while [ ! -f mix.exs ]; do
          if [ -z "$formatter_dir" ] && [ -f .formatter.exs ]; then
            formatter_dir="$PWD"
          fi
          if [ "$PWD" = / ]; then
            cd "''${formatter_dir:-$dir}"
            break
          fi
          cd ..
        done
        exec mix format --stdin-filename "$file" -
      ''
      "helix-mix-format"
      "%{buffer_name}"
    ];
  };
in
{
  language-server.expert = {
    command = "expert";
    args = [ "--stdio" ];
  };
  language-server.nil.command = "nil";
  language-server.nixd.command = "nixd";
  language-server.graphql-language-service = {
    command = "graphql-lsp";
    args = [
      "server"
      "-m"
      "stream"
    ];
  };
  language-server.sqls.command = "sqls";

  language = [
    {
      name = "elixir";
      language-servers = [ "expert" ];
      auto-format = true;
      formatter = mixFormatter;
    }
    {
      name = "heex";
      language-servers = [ "expert" ];
      auto-format = true;
      formatter = mixFormatter;
    }
    {
      name = "nix";
      language-servers = [
        "nil"
        "nixd"
      ];
      auto-format = true;
      formatter = {
        command = "nixfmt";
        args = [ "-" ];
      };
    }
    {
      name = "graphql";
      language-servers = [ "graphql-language-service" ];
      auto-format = true;
      formatter = {
        command = "prettier";
        args = [
          "--parser"
          "graphql"
          "--stdin-filepath"
          "%{buffer_name}"
        ];
      };
    }
    {
      name = "sql";
      language-servers = [ "sqls" ];
      auto-format = true;
      formatter.command = "sleek";
    }
  ];
}
