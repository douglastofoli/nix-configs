"""Run with python3 tests/helix-mix.py. Requires Nix, no Elixir installation."""

import json
import os
from pathlib import Path
import subprocess
import tempfile

languages = Path(__file__).resolve().parents[1] / "modules/editors/helix/_languages.nix"
config = json.loads(
    subprocess.check_output(["nix", "eval", "--json", "--file", languages, "language"])
)

with tempfile.TemporaryDirectory() as tmp:
    root = Path(tmp).resolve()
    mix = root / "mix"
    mix.write_text('#!/bin/sh\nprintf "%s\\n" "$PWD" "$@"\ncat\n')
    mix.chmod(0o755)

    def check(language, project, filename):
        formatter = next(lang["formatter"] for lang in config if lang["name"] == language)
        file = root / filename
        file.parent.mkdir(parents=True, exist_ok=True)
        args = [arg.replace("%{buffer_name}", filename) for arg in formatter["args"]]
        output = subprocess.check_output(
            [formatter["command"], *args],
            cwd=file.parent,
            env={**os.environ, "PATH": f"{root}:{os.environ['PATH']}"},
            text=True,
            input="unsaved buffer",
        )
        expected = f"{project}\nformat\n--stdin-filename\n{file}\n-\nunsaved buffer"
        assert output == expected, (output, expected)

    check("elixir", root / "loose", "loose/example.ex")
    (root / ".formatter.exs").touch()
    check("elixir", root, "lib/scripts/example.exs")
    web = root / "lib/web"
    web.mkdir()
    (root / ".formatter.exs").write_text('[subdirectories: ["lib/web"]]')
    (web / ".formatter.exs").write_text("[plugins: [Phoenix.LiveView.HTMLFormatter]]")
    check("heex", web, "lib/web/live/page.heex")
    (root / "mix.exs").touch()
    check("heex", root, "lib/web/live/page.heex")
    check("elixir", root, "lib/nested/example.ex")
    app = root / "apps/web"
    app.mkdir(parents=True)
    (app / "mix.exs").touch()
    check("elixir", app, "apps/web/lib/example.ex")
    (app / ".formatter.exs").touch()
    check("heex", app, "apps/web/lib/live view/page name.heex")
