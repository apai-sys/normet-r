"""One catalogue of the analyses, and the native runner's CLI parser generated from it.

``gui/catalog/analyses.json`` declares every CLI command, its options, defaults and
choices. ``native-mac/bridge/_catalog_generated.py`` is generated from it and is the
only parser ``r_cli.py`` builds; ``--check`` keeps the two in step. For the pilot
analyses the catalogue also names the R function behind the command, the MCP tools
that reach it and the window methods that run it, which ``--audit`` checks.

    python gui/tools/gen_catalog.py --golden gui/tests/parser_golden.json
    python gui/tools/gen_catalog.py --bootstrap   # catalogue from the live parser
    python gui/tools/gen_catalog.py --write       # the generated parser
    python gui/tools/gen_catalog.py --check       # no diff
    python gui/tools/gen_catalog.py --audit       # catalogue <-> R, MCP, window
"""

from __future__ import annotations

import argparse
import importlib
import json
import pprint
import subprocess
import sys
from pathlib import Path
from typing import Any

HERE = Path(__file__).resolve().parent
GUI = HERE.parent
ROOT = GUI.parent
BRIDGE = ROOT / "native-mac" / "bridge"
CATALOG = GUI / "catalog" / "analyses.json"
GENERATED = BRIDGE / "_catalog_generated.py"
GOLDEN = GUI / "tests" / "parser_golden.json"

for path in (str(BRIDGE), str(GUI)):
    if path not in sys.path:
        sys.path.insert(0, path)

_TYPE_NAMES = {str: "str", int: "int", float: "float"}
_TYPE_CALLABLES = {"str": str, "int": int, "float": float}


def _action_kind(action: argparse.Action) -> str:
    if isinstance(action, argparse._StoreTrueAction):
        return "store_true"
    if isinstance(action, argparse._StoreFalseAction):
        return "store_false"
    if isinstance(action, argparse._CountAction):
        return "count"
    if isinstance(action, argparse._AppendAction):
        return "append"
    return "store"


def _jsonable(value: Any) -> Any:
    if value is argparse.SUPPRESS:
        return None
    if isinstance(value, (str, int, float, bool)) or value is None:
        return value
    if isinstance(value, (list, tuple)):
        return [_jsonable(v) for v in value]
    return str(value)


def action_spec(action: argparse.Action) -> dict[str, Any] | None:
    if isinstance(action, (argparse._HelpAction, argparse._SubParsersAction)):
        return None
    spec: dict[str, Any] = {
        "kind": "positional" if not action.option_strings else "optional",
        "dest": action.dest,
        "action": _action_kind(action),
        "option_strings": list(action.option_strings),
        "required": bool(action.required),
        "default": _jsonable(action.default),
        "choices": _jsonable(list(action.choices)) if action.choices is not None else None,
        "nargs": _jsonable(action.nargs),
        "type": _TYPE_NAMES.get(action.type) if action.type is not None else None,
        "metavar": action.metavar,
        "help": action.help if isinstance(action.help, str) else None,
    }
    return spec


def compact(action: dict[str, Any]) -> dict[str, Any]:
    """The action without its empty keys: the catalogue stores only what is set."""
    return {k: v for k, v in action.items() if v not in (None, [], {})}


def parser_spec(parser: argparse.ArgumentParser) -> dict[str, Any]:
    sub = next(a for a in parser._actions if isinstance(a, argparse._SubParsersAction))
    commands = []
    for name, subparser in sub.choices.items():
        commands.append(
            {
                "command": name,
                "help": subparser.description,
                "defaults": {
                    k: _jsonable(v) for k, v in subparser._defaults.items() if k != "func"
                },
                "actions": [s for s in (action_spec(a) for a in subparser._actions) if s],
            }
        )
    return {"prog": parser.prog, "description": parser.description, "commands": commands}


def live_spec() -> dict[str, Any]:
    import r_cli

    return parser_spec(r_cli.build_parser())


def _metadata(catalog: dict[str, Any]) -> dict[str, dict[str, Any]]:
    keys = ("r", "mcp", "qt", "isolated", "unsupported", "notes")
    return {
        cmd["command"]: {k: cmd[k] for k in keys if cmd.get(k)}
        for cmd in catalog.get("commands", [])
        if any(cmd.get(k) for k in keys)
    }


def bootstrap() -> None:
    spec = live_spec()
    old = json.loads(CATALOG.read_text(encoding="utf-8")) if CATALOG.exists() else {}
    meta = _metadata(old)
    for command in spec["commands"]:
        command["actions"] = [compact(a) for a in command["actions"]]
        if not command["defaults"]:
            del command["defaults"]
        command.update(meta.pop(command["command"], {}))
    data = {"schema": 1, **spec}
    # What the commands do not carry: the job and tool plumbing the package's MCP
    # server also serves, listed so the audit can account for every tool.
    if "infrastructure" in old:
        data["infrastructure"] = old["infrastructure"]
    CATALOG.parent.mkdir(parents=True, exist_ok=True)
    CATALOG.write_text(json.dumps(data, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")
    print(f"wrote {CATALOG} ({len(spec['commands'])} commands)")


def _add_argument(parser: argparse.ArgumentParser, action: dict[str, Any]) -> None:
    kwargs: dict[str, Any] = {}
    if action["action"] != "store":
        kwargs["action"] = action["action"]
    if action.get("type"):
        kwargs["type"] = _TYPE_CALLABLES[action["type"]]
    kwargs["default"] = action.get("default")
    if action.get("required") and action["kind"] == "optional":
        kwargs["required"] = True
    if action.get("choices") is not None:
        kwargs["choices"] = action["choices"]
    if action.get("nargs") is not None and action["action"] == "store":
        kwargs["nargs"] = action["nargs"]
    if action.get("metavar") is not None:
        kwargs["metavar"] = action["metavar"]
    if action.get("help") is not None:
        kwargs["help"] = action["help"]
    if action["kind"] == "positional":
        parser.add_argument(action["dest"], **kwargs)
    else:
        parser.add_argument(*action["option_strings"], dest=action["dest"], **kwargs)


def generate(catalog: dict[str, Any]) -> str:
    commands = [
        {
            "command": c["command"],
            "help": c.get("help"),
            "defaults": c.get("defaults") or {},
            "actions": c["actions"],
            **({"unsupported": True} if c.get("unsupported") else {}),
        }
        for c in catalog["commands"]
    ]
    body = pprint.pformat(commands, width=110, sort_dicts=False)
    return (
        '"""The native runner\'s CLI, generated from gui/catalog/analyses.json.\n\n'
        "Do not edit: change the catalogue and run ``gui/tools/gen_catalog.py --write``.\n"
        '"""\n\n'
        "from __future__ import annotations\n\n"
        "import argparse\n"
        "from collections.abc import Callable\n\n"
        f"PROG = {catalog['prog']!r}\n"
        f"DESCRIPTION = {catalog['description']!r}\n\n"
        f"COMMANDS: list[dict] = {body}\n\n"
        "_TYPE = {'str': str, 'int': int, 'float': float}\n\n\n"
        "def _add(parser: argparse.ArgumentParser, action: dict) -> None:\n"
        "    kwargs: dict = {}\n"
        "    if action['action'] != 'store':\n"
        "        kwargs['action'] = action['action']\n"
        "    if action.get('type'):\n"
        "        kwargs['type'] = _TYPE[action['type']]\n"
        "    kwargs['default'] = action.get('default')\n"
        "    if action.get('required') and action['kind'] == 'optional':\n"
        "        kwargs['required'] = True\n"
        "    if action.get('choices') is not None:\n"
        "        kwargs['choices'] = action['choices']\n"
        "    if action.get('nargs') is not None and action['action'] == 'store':\n"
        "        kwargs['nargs'] = action['nargs']\n"
        "    if action.get('metavar') is not None:\n"
        "        kwargs['metavar'] = action['metavar']\n"
        "    if action.get('help') is not None:\n"
        "        kwargs['help'] = action['help']\n"
        "    if action['kind'] == 'positional':\n"
        "        parser.add_argument(action['dest'], **kwargs)\n"
        "    else:\n"
        "        parser.add_argument(*action['option_strings'], dest=action['dest'], **kwargs)\n\n\n"
        "def build_parser(handlers: dict[str, Callable[..., int]]) -> argparse.ArgumentParser:\n"
        "    parser = argparse.ArgumentParser(prog=PROG, description=DESCRIPTION)\n"
        "    sub = parser.add_subparsers(dest='subcommand', required=True)\n"
        "    for command in COMMANDS:\n"
        "        child = sub.add_parser(command['command'])\n"
        "        for action in command['actions']:\n"
        "            _add(child, action)\n"
        "        if command.get('defaults'):\n"
        "            child.set_defaults(**command['defaults'])\n"
        "        child.set_defaults(func=handlers[command['command']])\n"
        "    return parser\n"
    )


def write_generated(catalog: dict[str, Any]) -> None:
    GENERATED.write_text(generate(catalog), encoding="utf-8")
    print(f"wrote {GENERATED}")


def check(catalog: dict[str, Any]) -> bool:
    text = generate(catalog)
    old = GENERATED.read_text(encoding="utf-8") if GENERATED.exists() else ""
    if text == old:
        print(f"{GENERATED.name}: current")
        return True
    print(f"{GENERATED}: differs; run gen_catalog.py --write")
    return False


def _mcp_names() -> set[str] | None:
    code = (
        "suppressPackageStartupMessages(library(normet)); "
        "tools <- get('.nm_mcp_tools', envir = asNamespace('normet'))(); "
        "cat(jsonlite::toJSON(vapply(tools, function(t) t$name, character(1)), auto_unbox = TRUE))"
    )
    try:
        out = subprocess.run(
            ["Rscript", "--vanilla", "-e", code], capture_output=True, text=True, check=False
        )
    except OSError:
        return None
    if out.returncode != 0:
        print("MCP: R did not answer:", out.stderr.strip().splitlines()[-1:] or "")
        return None
    try:
        return set(json.loads(out.stdout))
    except ValueError:
        print("MCP: R answered something else:", out.stdout[:200])
        return None


def _r_exports(names: set[str]) -> set[str] | None:
    if not names:
        return set()
    quoted = ", ".join(json.dumps(n) for n in sorted(names))
    code = (
        "suppressPackageStartupMessages(library(normet)); "
        f"exports <- getNamespaceExports('normet'); missing <- setdiff(c({quoted}), exports); "
        "cat(jsonlite::toJSON(missing, auto_unbox = TRUE))"
    )
    try:
        out = subprocess.run(
            ["Rscript", "--vanilla", "-e", code], capture_output=True, text=True, check=False
        )
    except OSError:
        return None
    if out.returncode != 0:
        print("R: did not answer:", out.stderr.strip().splitlines()[-1:] or "")
        return None
    try:
        return set(json.loads(out.stdout))
    except ValueError:
        return None


def _qt_missing(symbols: set[str]) -> set[str] | None:
    if not symbols:
        return set()
    try:
        main = importlib.import_module("normet_r_gui.main_window")
        scm = importlib.import_module("normet_r_gui.scm_window")
    except Exception as exc:  # noqa: BLE001 - no Qt here: the audit skips it
        print(f"Qt: not importable ({exc.__class__.__name__}: {exc})")
        return None
    classes = [main.MainWindow, scm.SCMWindow]
    missing = set()
    for symbol in symbols:
        if not any(hasattr(cls, symbol) for cls in classes):
            missing.add(symbol)
    return missing


def _cli_view(help_: str | None, defaults: dict[str, Any] | None, actions: list[dict]) -> dict:
    """One command's comparable shape: empties left out on both sides."""
    view: dict[str, Any] = {"actions": [compact(a) for a in actions]}
    if help_:
        view["help"] = help_
    if defaults:
        view["defaults"] = defaults
    return view


def audit(catalog: dict[str, Any]) -> bool:
    ok = True
    spec = live_spec()
    declared = {
        c["command"]: _cli_view(c.get("help"), c.get("defaults"), c["actions"])
        for c in catalog["commands"]
    }
    live = {
        c["command"]: _cli_view(c["help"], c["defaults"], c["actions"]) for c in spec["commands"]
    }
    if declared != live:
        ok = False
        missing = sorted(set(live) - set(declared))
        extra = sorted(set(declared) - set(live))
        print(f"CLI: differs from the live parser; missing {missing}, extra {extra}")
        for name in sorted(set(live) & set(declared)):
            if declared[name] != live[name]:
                print(f"  {name}: the catalogue and the parser disagree")
    else:
        print(f"CLI: {len(declared)} commands match the parser")

    infra = catalog.get("infrastructure") or {}
    mcp_listed = {name for c in catalog["commands"] for name in c.get("mcp", [])}
    mcp_listed |= set(infra.get("mcp", []))
    mcp = _mcp_names()
    if mcp is not None:
        missing = mcp_listed - mcp
        unmapped = mcp - mcp_listed
        if missing:
            ok = False
            print(f"MCP: the catalogue names {sorted(missing)} that the package does not serve")
        if unmapped:
            ok = False
            print(
                f"MCP: {len(unmapped)} tool(s) the catalogue does not account for: "
                f"{sorted(unmapped)} — add each to its command or to 'infrastructure'"
            )
        if not missing and not unmapped:
            print(f"MCP: all {len(mcp)} tools catalogued")

    funcs = {name for c in catalog["commands"] for name in c.get("r", [])}
    missing = _r_exports(funcs)
    if missing is not None:
        if missing:
            ok = False
            print(f"R: catalogue names {sorted(missing)} the package does not export")
        else:
            print(f"R: {len(funcs)} catalogued functions exported")

    qt = {name for c in catalog["commands"] for name in c.get("qt", [])}
    missing = _qt_missing(qt)
    if missing is not None:
        if missing:
            ok = False
            print(f"Qt: catalogue names {sorted(missing)} the window does not have")
        else:
            print(f"Qt: {len(qt)} catalogued methods present")
    return ok


def main(argv: list[str] | None = None) -> int:
    p = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    p.add_argument("--golden", type=Path, help="write the live parser's spec here")
    p.add_argument("--bootstrap", action="store_true", help="write the catalogue from the live parser")
    p.add_argument("--write", action="store_true", help="write the generated parser")
    p.add_argument("--check", action="store_true", help="the generated parser is current")
    p.add_argument("--audit", action="store_true", help="catalogue <-> parser, R, MCP, window")
    a = p.parse_args(argv)

    if a.golden:
        spec = live_spec()
        a.golden.parent.mkdir(parents=True, exist_ok=True)
        a.golden.write_text(json.dumps(spec, indent=2, ensure_ascii=False, sort_keys=True) + "\n", encoding="utf-8")
        print(f"wrote {a.golden} ({len(spec['commands'])} commands)")
        return 0
    if a.bootstrap:
        bootstrap()
        return 0
    if not CATALOG.exists():
        p.error(f"{CATALOG} is missing; run --bootstrap first")
    catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
    if a.write:
        write_generated(catalog)
        return 0
    if a.check:
        return 0 if check(catalog) else 1
    if a.audit:
        return 0 if audit(catalog) else 1
    p.print_help()
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
