#!/usr/bin/env python3
"""Semantic lint for the model-facing guidance corpus."""

import argparse
import json
import re
import sys
from pathlib import Path


REPO = Path(__file__).resolve().parents[2]
CATALOG_PATH = REPO / "framework/guidance/capabilities.json"
SURFACES = [
    REPO / "framework/APP-CODER-AGENTS.md",
    REPO / "framework/API-CHEATSHEET.md",
]
SURFACES.extend(sorted((REPO / "framework/api-cheatsheet").glob("*.md")))
SURFACES.extend(sorted((REPO / "framework/.skeleton/.agents/skills").glob("*/SKILL.md")))
SURFACES.extend(
    sorted((REPO / "framework/.skeleton/.agents/skills").glob("*/references/*.md"))
)
# Codex loads 32 KiB of AGENTS.md and cuts tool output over 40,000 bytes.
APP_AGENTS_PARTS = [REPO / "infra/app-sdk/new-app/AGENTS.md", REPO / "framework/APP-CODER-AGENTS.md"]
APP_AGENTS_MAX_BYTES = 30_000
SKILL_DOCUMENTS = sorted((REPO / "framework/.skeleton/.agents/skills").rglob("*.md"))
SKILL_DOCUMENT_MAX_BYTES = 39_000
# Documents still to split. Lower a number when its document shrinks; add none.
OVERSIZED_SKILL_BYTES = {
    "frontend-tyrian/SKILL.md": 87_500,
    "tests/SKILL.md": 53_500,
    "tracked-effect/SKILL.md": 62_000,
}
EDIT_WORDS = (
    r"\b(?:edit|modify|write(?:\s+to)?|customi[sz]e|override|change|update|configure|alter|"
    r"replace|tweak|adjust|set(?:\s+up)?)\b"
)
NEGATED_EDIT = rf"\b(?:never|do not|don't|must not|should not|cannot|can't)\s+{EDIT_WORDS}"


def load_catalog():
    with CATALOG_PATH.open() as fh:
        return json.load(fh)


def lint_text(label, text, catalog):
    errors = []
    for deprecated in catalog["deprecatedVocabulary"]:
        for match in re.finditer(rf"(?<![A-Za-z0-9_]){re.escape(deprecated)}(?![A-Za-z0-9_])", text):
            line = text.count("\n", 0, match.start()) + 1
            errors.append(f"{label}:{line}: deprecated vocabulary `{deprecated}`")

    for item in catalog["paths"]:
        if item["ownership"] not in {"framework-managed", "generated"}:
            continue
        path = item["path"]
        cursor = 0
        for statement in re.split(r"(?<=[.!?])\s+|\s*;\s*|\n(?=\s*[-|])", text):
            start = text.find(statement, cursor)
            if start < 0:
                start = cursor
            cursor = start + len(statement)
            lower = statement.lower()
            plain = lower.replace("*", "").replace("`", "")
            effective = re.sub(NEGATED_EDIT, "", plain)
            escaped_path = re.escape(path.lower())
            direct_edit = re.search(rf"{EDIT_WORDS}.{{0,40}}{escaped_path}", effective)
            anaphoric_edit = re.search(rf"{escaped_path}.{{0,120}}{EDIT_WORDS}", effective)
            if not direct_edit and not anaphoric_edit:
                continue
            if "not app-edited" in plain:
                continue
            line = text.count("\n", 0, start) + 1
            errors.append(
                f"{label}:{line}: tells the agent to edit {item['ownership']} path `{path}`"
            )
    return errors


def catalog_errors(catalog):
    errors = []
    for item in catalog["paths"]:
        source = item.get("source")
        producer = item.get("producer")
        if source and not (REPO / source).exists():
            errors.append(f"capabilities.json: missing source `{source}` for `{item['path']}`")
        if item["ownership"] == "generated" and not producer:
            errors.append(f"capabilities.json: generated path `{item['path']}` has no producer")
        if producer and not (REPO / producer).exists():
            errors.append(f"capabilities.json: missing producer `{producer}` for `{item['path']}`")
    return errors


def size_error(label, size, limit):
    if size <= limit:
        return []
    return [f"{label}: {size} bytes, over the {limit} an agent reads whole; move a subject to its own skill"]


def exemption_errors(exempt_names, size_by_name):
    return [
        f"{name}: gone or within {SKILL_DOCUMENT_MAX_BYTES} bytes; drop it from OVERSIZED_SKILL_BYTES"
        for name in exempt_names
        if size_by_name.get(name, 0) <= SKILL_DOCUMENT_MAX_BYTES
    ]


def size_errors():
    errors = size_error(
        "AGENTS.md of a new app (" + " + ".join(str(part.relative_to(REPO)) for part in APP_AGENTS_PARTS) + ")",
        sum(part.stat().st_size for part in APP_AGENTS_PARTS),
        APP_AGENTS_MAX_BYTES,
    )
    size_by_name = {
        "/".join(document.parts[document.parts.index("skills") + 1 :]): document.stat().st_size
        for document in SKILL_DOCUMENTS
    }
    for name, size in size_by_name.items():
        errors.extend(size_error(name, size, OVERSIZED_SKILL_BYTES.get(name, SKILL_DOCUMENT_MAX_BYTES)))
    errors.extend(exemption_errors(OVERSIZED_SKILL_BYTES, size_by_name))
    return errors


def self_test(catalog):
    cases = {
        "deprecated": "Return CommandError from the handler.",
        "managed": "Edit tailwind.config.js to change the font.",
        "generated": "Modify web/app.css for the new palette.",
        "change": "Change tailwind.config.js for this app.",
        "update": "Update web/app.css with the new styles.",
        "configure": "Configure tailwind.config.js with another content glob.",
        "alter": "Alter web/app.css directly.",
        "replace": "Replace tailwind.config.js with a custom file.",
        "tweak": "Tweak web/app.css until it looks right.",
        "adjust": "Adjust tailwind.config.js for the new font.",
        "set-up": "Set up tailwind.config.js with a plugin.",
    }
    failures = []
    for name, text in cases.items():
        if not lint_text(f"fixture-{name}", text, catalog):
            failures.append(f"self-test fixture `{name}` unexpectedly passed")
    missing = json.loads(json.dumps(catalog))
    missing["paths"][0]["source"] = "framework/definitely-missing"
    if not catalog_errors(missing):
        failures.append("self-test missing-path fixture unexpectedly passed")
    repeated = "Change tailwind.config.js once.\n\nChange tailwind.config.js again."
    repeated_errors = lint_text("fixture-lines", repeated, catalog)
    if len(repeated_errors) != 2 or not repeated_errors[1].startswith("fixture-lines:3:"):
        failures.append("self-test repeated-statement line reporting is incorrect")
    negated = "Do not update web/app.css; update app.css.src instead."
    if lint_text("fixture-negated", negated, catalog):
        failures.append("self-test negated managed-path mutation unexpectedly failed")
    if size_error("fixture-size", 10, 10) or not size_error("fixture-size", 11, 10):
        failures.append("self-test size limit is incorrect")
    sizes = {"large": SKILL_DOCUMENT_MAX_BYTES + 1, "small": SKILL_DOCUMENT_MAX_BYTES}
    if len(exemption_errors(["large", "small", "missing"], sizes)) != 2:
        failures.append("self-test stale size exemption is incorrect")
    return failures


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--self-test", action="store_true")
    parser.add_argument("surfaces", nargs="*", help="extra guidance files to lint")
    args = parser.parse_args()
    try:
        catalog = load_catalog()
    except (OSError, json.JSONDecodeError) as exc:
        print(f"cannot load guidance catalog: {exc}", file=sys.stderr)
        return 1

    errors = [*catalog_errors(catalog), *size_errors()]
    if args.self_test:
        errors.extend(self_test(catalog))
    surfaces = [*SURFACES, *(Path(name).resolve() for name in args.surfaces)]
    for surface in surfaces:
        if not surface.is_file():
            errors.append(f"missing guidance surface: {surface.relative_to(REPO)}")
            continue
        errors.extend(lint_text(str(surface.relative_to(REPO)), surface.read_text(), catalog))
    if errors:
        print("\n".join(errors), file=sys.stderr)
        return 1
    print(f"guidance semantic checks passed ({len(surfaces)} surfaces)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
