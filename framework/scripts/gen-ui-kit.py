#!/usr/bin/env python3
"""Generate the compact ui-kit skill and per-source usage cards from Scaladoc."""

import argparse
import difflib
import importlib.util
import re
import sys
from pathlib import Path


REPO = Path(__file__).resolve().parents[2]
UI_SOURCE = REPO / "framework/js/ui"
CHEATSHEET_GENERATOR = REPO / "framework/scripts/gen-api-cheatsheet.py"
SKILL_DIR = REPO / "framework/.skeleton/.agents/skills/ui-kit"
SKILL = SKILL_DIR / "SKILL.md"
REFERENCES = SKILL_DIR / "references"
DESCRIPTION = (
    "Use whenever building a Tyrian page and a UI primitive is needed. "
    "Routes to generated, source-backed usage cards for marcel.ui components; prefer these "
    "components over hand-rolled controls."
)

CATEGORIES = {
    "Forms and actions": {
        "button", "form_ui", "input", "label", "checkbox", "radio_group", "select", "textarea",
        "switch", "toggle", "toggle_group", "slider", "input_otp", "combobox", "date_picker",
        "date_input", "week_input", "money_input", "time_input", "number_input", "file_input", "color_input",
        "interval_input",
        "calendar",
    },
    "Navigation and layout": {
        "sidebar", "tabs", "breadcrumb", "pagination", "accordion", "collapsible", "separator",
        "scroll_area", "aspect_ratio", "carousel",
    },
    "Overlays and menus": {
        "dialog", "alert_dialog", "dropdown_menu", "context_menu", "menubar", "popover",
        "tooltip", "hover_card", "sheet", "command",
    },
    "Data and feedback": {
        "table", "data_table", "chart", "card", "badge", "alert", "empty_state", "avatar",
        "status_dot", "progress", "spinner", "skeleton", "toast", "markdown",
    },
}


COMPANION_EXTENSION = re.compile(
    r"^extension\s*\([^:)]*:\s*([A-Z][A-Za-z0-9_]*)\.type\)", re.MULTILINE
)
COMPANION_MEMBER = re.compile(r"[ \t]*\n\s+def\s+([a-z][A-Za-z0-9_]*)")


def public_names(text):
    names = re.findall(
        r"^(?:final\s+|sealed\s+|case\s+)*(?:object|enum|trait|class)\s+([A-Z][A-Za-z0-9_]*)",
        text,
        re.MULTILINE,
    )
    for heading in COMPANION_EXTENSION.finditer(text):
        member = COMPANION_MEMBER.match(text, heading.end())
        if member is None:
            raise ValueError(
                f"`{heading.group(0)}` needs a plain `def` on the next line to name its card"
            )
        names.append(f"{heading.group(1)}.{member.group(1)}")
    return list(dict.fromkeys(names))


def clean_scaladoc(block):
    body = block[3:-2]
    lines = []
    for line in body.splitlines():
        line = re.sub(r"^\s*\* ?", "", line).rstrip()
        lines.append(line)
    return "\n".join(lines).strip()


def scaladoc_blocks(text):
    """Yield each `/** ... */`, closing at the matching `*/` as Scala's nested comments do."""
    start = text.find("/**")
    while start != -1:
        depth = 0
        position = start
        while position < len(text):
            if text.startswith("/*", position):
                depth += 1
                position += 2
            elif text.startswith("*/", position):
                depth -= 1
                position += 2
                if depth == 0:
                    break
            else:
                position += 1
        if depth != 0:
            raise ValueError(f"unterminated Scaladoc starting at offset {start}")
        yield text[start:position]
        start = text.find("/**", position)


def example_docs(text):
    docs = []
    for block in scaladoc_blocks(text):
        doc = clean_scaladoc(block)
        if "```scala" in doc:
            docs.append(doc)
    return docs


def cheatsheet_area_by_source():
    spec = importlib.util.spec_from_file_location("gen_api_cheatsheet", CHEATSHEET_GENERATOR)
    generator = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(generator)
    return {
        REPO / "framework" / source: area.slug for area in generator.AREAS for source in area.sources
    }


def signature_reference(item):
    if item["cheatsheet_area"]:
        return f"`framework/api-cheatsheet/{item['cheatsheet_area']}.md` or the source"
    return "the source"


def card_key(source):
    words = re.sub(r"(?<=[a-z0-9])(?=[A-Z])|(?<=[A-Z])(?=[A-Z][a-z])", "_", source.stem)
    return words.lower()


def category(stem):
    for name, members in CATEGORIES.items():
        if stem in members:
            return name
    return "Other primitives"


def component_title(item):
    normalized_stem = item["stem"].replace("_", "").lower()
    exact = next(
        (name for name in item["names"] if name.replace(".", "").lower() == normalized_stem), None
    )
    if exact:
        return exact
    acronyms = {"otp": "OTP", "ui": "UI"}
    return "".join(acronyms.get(part, part.capitalize()) for part in item["stem"].split("_"))


def components():
    result = []
    area_by_source = cheatsheet_area_by_source()
    for source in sorted(UI_SOURCE.glob("*.scala"), key=card_key):
        text = source.read_text()
        names = public_names(text)
        if not names:
            continue
        result.append(
            {
                "stem": card_key(source),
                "source": source,
                "names": names,
                "docs": example_docs(text),
                "category": category(card_key(source)),
                "cheatsheet_area": area_by_source.get(source),
            }
        )
    return result


def render_card(item):
    names = ", ".join(f"`{name}`" for name in item["names"])
    lines = [
        f"# {component_title(item)}",
        "",
        f"Public API: {names}.",
        "",
        f"Source of truth: `framework/js/ui/{item['source'].name}`. For exact signatures, read "
        f"{signature_reference(item)}; this card deliberately does not duplicate them.",
        "",
    ]
    if item["docs"]:
        lines.extend(["## Source-backed usage", ""])
        for doc in item["docs"]:
            lines.extend([doc, ""])
    else:
        lines.extend(
            [
                "No worked example is currently present in this source file. Read "
                f"{signature_reference(item)} before using this primitive; do not infer a signature "
                "from an older app.",
                "",
            ]
        )
    return "\n".join(lines).rstrip() + "\n"


def render_skill(items):
    lines = [
        "---",
        'name: "ui-kit"',
        f'description: "{DESCRIPTION}"',
        "---",
        "",
        "# ui-kit — Marcel UI components",
        "",
        "Marcel provides a typed Tyrian component library under `marcel.ui.*`. Prefer it over raw",
        "controls: the components share design tokens, accessibility attributes, focus treatment,",
        "and interaction variants. Add `import marcel.ui.*` in a page, then read only the usage",
        "cards for the components you need.",
        "",
        "> **Every literal below that a person reads stands for a `shared/Copy.scala` definition.**",
        "> The `i18n` skill owns how real code renders copy, enum labels and values.",
        "",
        "For exact signatures, read what each card names: its `framework/api-cheatsheet/` area",
        "file when the card lists one, otherwise its linked Scala source. The cards below are",
        "generated from source Scaladoc, so examples have one owner.",
        "",
        "## Interaction model",
        "",
        "Interactive components are state-as-prop: the page model owns open/selected/pressed state",
        "and messages change it. Dialogs, menus, sheets, tabs, toggles, and similar components do",
        "not hide state in custom JavaScript. Toasts are the exception: emit a typed toast through",
        "`PageEffect` and let the shell own its queue.",
        "",
        "Use `cls` only for layout or a deliberate variant. Theme colors, fonts, radius, shadows,",
        "and custom animation belong in app-owned `app.css.src`; never edit `tailwind.config.js`.",
        "For conflicts on the same element, later utilities win: `cls` follows component defaults.",
        "`Card(cls = \"p-2\")` replaces its vertical padding; `p-4 px-2` keeps vertical padding.",
        "`CardTitle(cls = \"text-display text-success\")` changes both role and color.",
        "Custom CSS classes must avoid Tailwind utility prefixes such as `text-` or `bg-`: the",
        "merger interprets those names as utilities. Use an app-specific prefix instead.",
        "Follow the `ui-design` skill for the ownership contract.",
        "",
        "## Component index",
        "",
        "| Area | Components | Usage card |",
        "|---|---|---|",
    ]
    order = list(CATEGORIES) + ["Other primitives"]
    for area in order:
        for item in [candidate for candidate in items if candidate["category"] == area]:
            names = ", ".join(f"`{name}`" for name in item["names"])
            lines.append(f"| {area} | {names} | [reference](references/{item['stem']}.md) |")
    lines.extend(
        [
            "",
            "When no source example exists, the card says so explicitly and points to the real API.",
            "Add a worked example to the component Scaladoc—not this generated skill—then rerun",
            "`python3 framework/scripts/gen-ui-kit.py`.",
            "",
        ]
    )
    return "\n".join(lines)


def expected_files():
    items = components()
    expected = {SKILL: render_skill(items)}
    for item in items:
        expected[REFERENCES / f"{item['stem']}.md"] = render_card(item)
    return expected


def self_test():
    for file_name, key in [
        ("InputOTP.scala", "input_otp"),
        ("htmlEmpty.scala", "html_empty"),
        ("DatePicker.scala", "date_picker"),
        ("Button.scala", "button"),
    ]:
        assert card_key(Path(file_name)) == key, (file_name, card_key(Path(file_name)))
    nested = "/** a `/* b */` c */\nobject Shown\n/** d */"
    assert list(scaladoc_blocks(nested)) == ["/** a `/* b */` c */", "/** d */"]
    try:
        list(scaladoc_blocks("/** open /* inner */"))
        raise AssertionError("unterminated Scaladoc was accepted")
    except ValueError:
        pass
    extension = "object Kept\nextension (html: Html.type)\n  def empty[M]: Html[M] = ???\n"
    assert public_names(extension) == ["Kept", "Html.empty"], public_names(extension)
    try:
        public_names("extension (html: Html.type)\n  inline def empty = 1\n")
        raise AssertionError("an unnamed companion extension was accepted")
    except ValueError:
        pass


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args()
    self_test()
    expected = expected_files()
    stale = []
    for path, content in expected.items():
        current = path.read_text() if path.exists() else ""
        if current != content:
            stale.append(path)
            if args.check and path == SKILL:
                diff = difflib.unified_diff(
                    current.splitlines(), content.splitlines(),
                    fromfile=str(path.relative_to(REPO)), tofile="generated ui-kit/SKILL.md", lineterm="",
                )
                print("\n".join(list(diff)[:80]), file=sys.stderr)
    actual_refs = set(REFERENCES.glob("*.md")) if REFERENCES.exists() else set()
    extra = actual_refs - set(expected)
    if args.check:
        if stale or extra:
            print(
                "ui-kit guidance is stale; run framework/scripts/gen-ui-kit.py (stale: "
                + ", ".join(str(path.relative_to(REPO)) for path in stale[:8])
                + ")",
                file=sys.stderr,
            )
            return 1
        print(f"ui-kit guidance is current ({len(expected) - 1} usage cards)")
        return 0

    REFERENCES.mkdir(parents=True, exist_ok=True)
    for path in extra:
        path.unlink()
    for path, content in expected.items():
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content)
    print(f"generated ui-kit index and {len(expected) - 1} usage cards")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
