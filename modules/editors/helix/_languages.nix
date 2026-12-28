let
  mixFormatter = {
    command = "mix";
    args = [
      "format"
      "--stdin-filename"
      "%{buffer_name}"
      "-"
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
      file-types = [
        "ex"
        "exs"
      ];
      language-servers = [ "expert" ];
      auto-format = true;
      formatter = mixFormatter;
    }
    {
      name = "heex";
      file-types = [ "heex" ];
      language-servers = [ "expert" ];
      auto-format = true;
      formatter = mixFormatter;
    }
    {
      name = "nix";
      file-types = [ "nix" ];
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
      file-types = [
        "graphql"
        "gql"
      ];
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
      file-types = [ "sql" ];
      language-servers = [ "sqls" ];
      auto-format = true;
      formatter.command = "sleek";
    }
  ];
}
