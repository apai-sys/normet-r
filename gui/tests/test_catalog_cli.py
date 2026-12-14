"""The native runner's CLI is the catalogue, action for action.

``parser_golden.json`` is the parser as it stood before the catalogue took over;
the generated parser must reproduce it exactly, so the catalogue migration changes
no command's options, defaults or choices.
"""

from __future__ import annotations

import json
import sys
from pathlib import Path

GUI = Path(__file__).resolve().parents[1]
BRIDGE = GUI.parent / "native-mac" / "bridge"
for path in (str(BRIDGE), str(GUI / "tools")):
    if path not in sys.path:
        sys.path.insert(0, path)

from gen_catalog import parser_spec  # noqa: E402

GOLDEN = Path(__file__).resolve().parent / "parser_golden.json"


def _golden() -> dict:
    return json.loads(GOLDEN.read_text(encoding="utf-8"))


def test_the_generated_parser_is_the_golden_one():
    import _catalog_generated
    import r_cli

    golden = _golden()
    assert parser_spec(r_cli.build_parser()) == golden
    assert parser_spec(_catalog_generated.build_parser(r_cli._HANDLERS)) == golden


def test_the_catalogue_covers_every_command():
    import _catalog_generated
    import r_cli

    assert {c["command"] for c in _catalog_generated.COMMANDS} == set(r_cli._HANDLERS)


def test_the_generated_parser_is_current():
    import gen_catalog

    catalog = json.loads(gen_catalog.CATALOG.read_text(encoding="utf-8"))
    assert gen_catalog.generate(catalog) == gen_catalog.GENERATED.read_text(encoding="utf-8")


def test_the_bridge_starts_every_supported_command():
    import _catalog_generated
    import normet_bridge

    supported = [c["command"] for c in _catalog_generated.COMMANDS if not c.get("unsupported")]
    assert normet_bridge._COMMANDS == supported
    assert not {"backtest", "deweather", "finetune", "icn-decompose", "impute"} & set(
        normet_bridge._COMMANDS
    )


def test_the_catalogue_bindings_resolve():
    """Every R function, MCP tool and window method the pilot catalogues exists."""
    import gen_catalog

    catalog = json.loads(gen_catalog.CATALOG.read_text(encoding="utf-8"))
    assert gen_catalog.audit(catalog)
