#!/usr/bin/env python3
"""Generate the framework API cheat-sheet from the framework source.

Extracts public declaration signatures, plus the `protected` members of
subclassable classes and traits, from the CURATED framework files, cut at their
bodies.

The output is one file per area under framework/api-cheatsheet/ plus the index
framework/API-CHEATSHEET.md naming each area's sources and main declarations.
Each area stays under AREA_BUDGET_CHARS so an agent whose command output is
truncated still reads a whole area in one command.

Signatures come from source declarations. Private implementation aliases are
expanded to their public type so every displayed signature is usable from app
code. Re-run this whenever the framework API changes; CI runs `--check`.

Usage:  python3 framework/scripts/gen-api-cheatsheet.py [--check]   (run from repo root)
"""
import argparse
import difflib
import os
import re
import sys
from enum import Enum
from typing import NamedTuple, Optional

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))  # framework/
INDEX_PATH = os.path.join(ROOT, "API-CHEATSHEET.md")
AREA_DIR = os.path.join(ROOT, "api-cheatsheet")
AREA_BUDGET_CHARS = 25_000


class Area(NamedTuple):
    slug: str
    purpose: str
    sources: tuple[str, ...]


class SourceApi(NamedTuple):
    package: str
    declarations: list[str]


AREAS = [
    Area(
        "model",
        "Core model: Event, EntityDef, CommandSpec, Rejection, EventDraft",
        ("shared/core/types.scala", "shared/core/Rejection.scala"),
    ),
    Area(
        "ids",
        "Ids, RefTo[E] and StoredFileRef",
        ("shared/core/ids.scala", "shared/entity/StoredFileRef.scala"),
    ),
    Area(
        "entities",
        "Entity values: Entity.create, row update/delete, per-field patches, ref resolve, entity annotations",
        (
            "shared/entity/MarcelEntity.scala",
            "shared/entity/entityExt.scala",
            "shared/entity/Patch.scala",
            "shared/entity/ConflictDecision.scala",
            "shared/entity/Conflict.scala",
            "shared/entity/refResolve.scala",
        ),
    ),
    Area(
        "primitives",
        "Domain primitives: NonEmptyString, MoneyCents, BoundedInt, durations, YearWeek, Email, …",
        (
            "shared/values/domainPrimitives.scala",
            "shared/values/YearWeek.scala",
            "shared/values/Email.scala",
        ),
    ),
    Area(
        "validation",
        "Validation: MarcelValidator, ValidationCode and FrameworkErrors",
        ("shared/forms/validation.scala", "shared/core/FrameworkErrors.scala"),
    ),
    Area(
        "intervals",
        "Intervals: DateTimeInterval, DateInterval, MonthInterval, TimeOfDayInterval",
        ("shared/values/intervals.scala",),
    ),
    Area(
        "server",
        "Command handlers, file uploads, server queries, live queries, TypedDb reads, entity history, migrations, AppTime, inbound webhooks",
        (
            "jvm/handlers/CommandHandler.scala",
            "jvm/platform/StoredFileRefPlatform.scala",
            "jvm/handlers/FileUpload.scala",
            "shared/read/QuerySpec.scala",
            "jvm/handlers/ServerQueryHandler.scala",
            "shared/read/LiveQuerySpec.scala",
            "jvm/handlers/LiveQueryHandler.scala",
            "shared/read/TypedDb.scala",
            "shared/read/RowTerm.scala",
            "shared/read/Slice.scala",
            "jvm/platform/PartialEntityViewPlatform.scala",
            "shared/read/EntityHistory.scala",
            "shared/async/asyncAuthority.scala",
            "shared/read/queries.scala",
            "shared/evolution/Migration.scala",
            "shared/evolution/migrations.scala",
            "shared/core/AppTime.scala",
            "jvm/webhooks/WebhookHandler.scala",
            "jvm/webhooks/WebhookVerifier.scala",
            "jvm/webhooks/WebhookChallenge.scala",
        ),
    ),
    Area(
        "access",
        "Access rules, read policy and ReadPredicate (scopes, row visibility), write policy (ownedBy)",
        (
            "shared/policy/access.scala",
            "shared/policy/ReadPolicy.scala",
            "shared/policy/ReadPredicate.scala",
            "shared/policy/writePolicy.scala",
        ),
    ),
    Area(
        "rules",
        "Writer rules: invariants, write constraints, workflows, temporal rules",
        (
            "shared/rules/Invariants.scala",
            "shared/rules/WriteConstraints.scala",
            "shared/rules/workflow.scala",
            "shared/rules/WorkflowCommands.scala",
            "shared/rules/TemporalRules.scala",
        ),
    ),
    Area(
        "pages",
        "Page wiring: MarcelTyrianApp, PageModel, PageEffect, routes and links, handles, UI messages",
        (
            "js/shell/MarcelTyrianApp.scala",
            "js/page/PageModel.scala",
            "js/page/PageEffect.scala",
            "js/page/Link.scala",
            "js/platform/StoredFileRefPlatform.scala",
            "js/page/DownloadFile.scala",
            "shared/routes/urlRoutes.scala",
            "shared/routes/PublicPages.scala",
            "js/page/StaticViews.scala",
            "js/page/ActionHandle.scala",
            "js/page/QueryHandle.scala",
            "js/page/Live.scala",
            "js/page/ConfirmedCommand.scala",
            "js/shell/AppViewMsg.scala",
        ),
    ),
    Area(
        "ui",
        "marcel.ui components: buttons, inputs, command palette, charts, layout",
        (
            "js/ui/htmlEmpty.scala",
            "js/ui/Button.scala",
            "js/ui/ButtonLink.scala",
            "js/ui/Input.scala",
            "js/ui/Command.scala",
            "js/ui/chart.scala",
            "js/ui/Sidebar.scala",
        ),
    ),
    Area(
        "typed-inputs",
        "marcel.ui typed inputs: number, date, month, week, date-time, money, time, color, file and intervals",
        (
            "js/ui/NumberInput.scala",
            "shared/forms/NumberDraft.scala",
            "js/ui/DateInput.scala",
            "js/ui/WeekInput.scala",
            "shared/forms/WeekDraft.scala",
            "js/ui/MoneyInput.scala",
            "js/ui/TimeInput.scala",
            "js/ui/ColorInput.scala",
            "shared/forms/FileContent.scala",
            "shared/forms/FileInputError.scala",
            "js/ui/FileInput.scala",
            "shared/forms/intervalForm.scala",
            "js/ui/IntervalInput.scala",
        ),
    ),
    Area(
        "forms",
        "Command forms: CommandFormHandle, the state every FormUi field reads and updates",
        (
            "js/page/CommandFormHandle.scala",
            "shared/forms/FormPath.scala",
            "shared/forms/FormSchema.scala",
        ),
    ),
    Area(
        "form-fields",
        "FormUi: command-form fields bound to a CommandFormHandle, with errors and submit",
        ("js/ui/FormUi.scala",),
    ),
    Area(
        "hatches",
        "The two escape hatches out of page code: imperative widgets and ports",
        (
            "js/interop/ImperativeWidget.scala",
            "js/interop/ports.scala",
            "js/interop/ClipboardPort.scala",
            "js/interop/ElementPort.scala",
            "js/interop/ViewportResizePort.scala",
            "js/interop/KeyPressPort.scala",
        ),
    ),
]

# (relative path under framework/, one-line purpose)
CURATED = [
    ("shared/core/types.scala", "Core types: Event, EntityDef, CommandSpec, EventDraft"),
    ("shared/core/Rejection.scala", "Rejection[Args]: the fields to mark and the message for a refused command"),
    ("shared/core/FrameworkErrors.scala", "Every error code the framework itself rejects with"),
    ("shared/read/TypedDb.scala", "TypedDb[Schema] — the typed read API handed to handlers/pages"),
    ("shared/read/RowTerm.scala", "RowFilter — what a `where` filter can say about a row's columns"),
    ("shared/read/Slice.scala", "PartialEntityView and slice results for @unbounded entity reads"),
    (
        "jvm/platform/PartialEntityViewPlatform.scala",
        "JVM-only reads: readHistory, and the full scan API of an @unbounded entity",
    ),
    ("shared/read/EntityHistory.scala", "HistoryEntry, EntityChange, ChangeOrigin: one record's history"),
    ("shared/async/asyncAuthority.scala", "JobPrincipal — who async work runs as (ChangeOrigin.Async)"),
    ("shared/read/queries.scala", "Typed query extensions on RawDb"),
    ("shared/values/domainPrimitives.scala", "Domain primitives: NonEmptyString, MoneyCents, BoundedInt, …"),
    ("shared/core/ids.scala", "Ids + RefTo[E] construction and accessors"),
    ("shared/entity/StoredFileRef.scala", "StoredFileRef — an entity field that points at a stored file"),
    ("shared/entity/MarcelEntity.scala", "MarcelEntity derivation, Entity.create and the entity annotations"),
    ("shared/entity/entityExt.scala", "row.update(_.copy(...)) and row.delete on an entity value"),
    ("shared/entity/Patch.scala", "Patch[S] and PatchShape[E]: per-field updates for EventDraft.updateEntity"),
    ("shared/entity/ConflictDecision.scala", "Overwrite or Reject(message): what a command does when the data changed since the person saw it"),
    ("shared/entity/Conflict.scala", "Conflict[Args]: which fields changed, the value seen and the current one"),
    ("shared/entity/refResolve.scala", "ref.resolve: a RefTo (or Option/List of them) to its entity"),
    ("shared/values/Email.scala", "Email — a parsed, canonical email address"),
    ("shared/values/YearWeek.scala", "YearWeek — a validated ISO week-based year and week"),
    ("shared/forms/WeekDraft.scala", "WeekDraft — native editing evidence and optional week parsing"),
    ("shared/forms/NumberDraft.scala", "NumberDraft — native editing evidence and optional number parsing"),
    (
        "shared/values/intervals.scala",
        "DateTimeInterval, DateInterval, MonthInterval, TimeOfDayInterval: contains, overlaps, encloses",
    ),
    ("shared/policy/access.scala", "Access rules (authenticated/public/sameUser/requireScope/deny)"),
    ("shared/policy/ReadPolicy.scala", "Read policy DSL (scopes, row visibility)"),
    ("shared/policy/ReadPredicate.scala", "ReadPredicate — the row-visibility predicates of a read policy"),
    ("shared/policy/writePolicy.scala", "Write policy DSL (WriteRule.ownedBy, per-verb rules)"),
    ("shared/rules/Invariants.scala", "Cross-entity invariants DSL"),
    ("shared/rules/WriteConstraints.scala", "Mutation-time domain constraints"),
    ("shared/rules/workflow.scala", "Lifecycle state machines"),
    ("shared/rules/WorkflowCommands.scala", "transition.command / transition.draft(id) for a declared transition"),
    ("shared/forms/validation.scala", "MarcelValidator + validation combinators"),
    ("shared/evolution/Migration.scala", "Migration — one dated data migration"),
    ("shared/evolution/migrations.scala", "MigrationRegistry / SchemaEvolution API"),
    (
        "shared/core/AppTime.scala",
        "AppTime — the app time zone and date/time conversions; read the current instant from Clock",
    ),
    ("shared/rules/TemporalRules.scala", "Temporal rules: row-derived timers, offsets, escalation, registration"),
    ("jvm/handlers/CommandHandler.scala", "CommandHandler / PureHandler / handle signature"),
    ("jvm/platform/StoredFileRefPlatform.scala", "StoredFileRef.upload — a handler declares a file to store"),
    ("jvm/handlers/FileUpload.scala", "FileUpload — the file and draft StoredFileRef.upload returns"),
    ("shared/read/QuerySpec.scala", "QuerySpec — a server query's args, result and access rule"),
    ("jvm/handlers/ServerQueryHandler.scala", "ServerQueryHandler — the server-query `run` signature"),
    ("shared/read/LiveQuerySpec.scala", "LiveQuerySpec — a live query's args, result and access rule"),
    ("jvm/handlers/LiveQueryHandler.scala", "LiveQueryHandler — the live-query `run` signature"),
    ("jvm/webhooks/WebhookHandler.scala", "WebhookHandler / WebhookRequest / WebhookResult (inbound webhooks)"),
    ("jvm/webhooks/WebhookVerifier.scala", "WebhookVerifier catalog (stripe/github/slack/svix/…)"),
    (
        "jvm/webhooks/WebhookChallenge.scala",
        "WebhookChallenge catalog (Meta hub.challenge / Slack url_verification registration)",
    ),
    ("js/page/ActionHandle.scala", "ActionHandle — command invocation state for pages"),
    ("js/page/QueryHandle.scala", "QueryHandle — argument-bound server-query state for pages"),
    ("js/page/Live.scala", "Live / Spec.watch(args) — a live query's latest result, read in a page view"),
    ("js/page/ConfirmedCommand.scala", "ConfirmedCommand — commandConfirmed hook payload (guard via .is)"),
    ("js/page/PageModel.scala", "PageModel — derived current-page model replacement"),
    ("js/page/PageEffect.scala", "PageEffect — one page-to-shell effect channel"),
    ("js/page/Link.scala", "Link / NavLink and PageEffect.Navigate targets — urlFor links, UrlString, NativePage, StoredFileRef; links also Email, PhoneNumber, DownloadFile"),
    ("js/platform/StoredFileRefPlatform.scala", "StoredFileRef.url — a stored file as an img src"),
    ("js/page/DownloadFile.scala", "DownloadFile — a file the page builds, saved through a Link"),
    ("shared/routes/urlRoutes.scala", "Routes / Route / urlFor / pageCase — the typed route table (js/AppRoutes.scala)"),
    ("shared/routes/PublicPages.scala", "PublicPages / DescribedPage / StaticPage / PageInfo / PageImage — title, link preview and sitemap of public pages (shared/AppPublicPages.scala)"),
    ("js/page/StaticViews.scala", "StaticViews / StaticView — the views of static pages (js/AppStaticViews.scala)"),
    ("js/shell/AppViewMsg.scala", "Typed app-global and page-local UI messages"),
    ("js/shell/MarcelTyrianApp.scala", "MarcelTyrianApp shell hooks and lifecycle"),
    ("js/interop/ImperativeWidget.scala", "ImperativeWidget / Widget — custom imperative widgets (js/widgets/)"),
    ("js/interop/ports.scala", "RequestPort / SubscriptionPort — ports (js/ports/)"),
    ("js/interop/ClipboardPort.scala", "ClipboardPort — read and write the system clipboard"),
    ("js/interop/ElementPort.scala", "ElementPort — focus, blur, scroll into view, select text"),
    ("js/interop/ViewportResizePort.scala", "ViewportResizePort — the window's size as it changes"),
    ("js/interop/KeyPressPort.scala", "KeyPressPort — every keydown, with its modifiers"),
    ("js/ui/htmlEmpty.scala", "Html.empty — an empty Html[M] node (renders nothing)"),
    ("js/ui/Button.scala", "marcel.ui Button (variants, sizes)"),
    ("js/ui/ButtonLink.scala", "marcel.ui ButtonLink (a link that looks like a Button)"),
    ("shared/forms/FileContent.scala", "FileContent — known readable bytes for typed commands"),
    ("shared/forms/FileInputError.scala", "FileInputError — structured selection and reading failures"),
    ("js/ui/FileInput.scala", "marcel.ui single-file selection and reading"),
    ("js/ui/Input.scala", "marcel.ui Input and native input types"),
    ("js/ui/NumberInput.scala", "marcel.ui typed native numeric editing"),
    ("js/ui/DateInput.scala", "marcel.ui typed date, month and date-time inputs"),
    ("js/ui/WeekInput.scala", "marcel.ui typed ISO week input"),
    ("js/ui/MoneyInput.scala", "marcel.ui typed locale-aware money input"),
    ("js/ui/TimeInput.scala", "marcel.ui typed local-time input"),
    ("js/ui/ColorInput.scala", "marcel.ui typed color selection with explicit confirmation"),
    ("shared/forms/intervalForm.scala", "IntervalEndpoint, IntervalEnd and the drafts an interval field edits"),
    ("js/ui/IntervalInput.scala", "marcel.ui typed interval inputs: two endpoint controls per field"),
    ("js/page/CommandFormHandle.scala", "CommandFormHandle — a command form's values, errors and submit"),
    ("shared/forms/FormPath.scala", "FormPath — a typed path to one command-form field"),
    ("shared/forms/FormSchema.scala", "FormSchema — the form a command's args derive"),
    ("js/ui/FormUi.scala", "marcel.ui form components"),
    ("js/ui/Command.scala", "marcel.ui command palette (Cmd+K search dialog)"),
    ("js/ui/chart.scala", "marcel.ui chart components"),
    ("js/ui/Sidebar.scala", "marcel.ui layout/sidebar components"),
]

CURATED_TYPES = {"shared/read/Slice.scala": {"Slice", "SliceOne", "PartialEntityView"}, "shared/read/RowTerm.scala": {"RowFilter", "RowTerm"}}

MODIFIERS = r"final|sealed|abstract|case|open|transparent|inline|lazy"
DECL = re.compile(
    r"^(?P<indent>\s*)"
    rf"(?P<modifiers>(?:(?:{MODIFIERS}|(?:private|protected)(?:\[[^\]]+\])?)\s+)*)"
    r"(?P<kind>def|class|trait|object|enum|given|extension|opaque\s+type|type|val|case)\b"
)
RESTRICTED_MODIFIER = re.compile(r"(?:private|protected)(?:\[[^\]]+\])?")
TOP_LEVEL_TYPE = re.compile(
    rf"^(?:(?:{MODIFIERS})\s+)*"
    r"(?:class|trait|object|enum|opaque\s+type|type)\s+(?P<name>[A-Za-z_][A-Za-z0-9_]*)"
)


class Kind(Enum):
    DEF = "def"
    CLASS = "class"
    TRAIT = "trait"
    OBJECT = "object"
    ENUM = "enum"
    GIVEN = "given"
    EXTENSION = "extension"
    OPAQUE_TYPE = "opaque type"
    TYPE = "type"
    VAL = "val"
    CASE = "case"


PUBLIC_MEMBER_OWNERS = {Kind.CLASS, Kind.TRAIT, Kind.OBJECT, Kind.ENUM, Kind.GIVEN, Kind.EXTENSION}
UNTYPED_VAL = re.compile(r"^\s*(?:(?:final|inline|lazy)\s+)*val\s+[A-Za-z_][A-Za-z0-9_]*\s*=(?![=>])")
PACKAGE = re.compile(r"^package\s+(?P<name>[A-Za-z0-9_.]+)\s*$")
PARENT = re.compile(r"\b(?:extends|with)\s+[A-Za-z_][A-Za-z0-9_.]*")
ANNOTATION = re.compile(r"@[A-Za-z_][A-Za-z0-9_.]*")


class Declaration(NamedTuple):
    kind: Kind
    modifiers: frozenset
    are_members_listed: bool = False
    is_visible: bool = True

    @classmethod
    def parsed(cls, match):
        kind = Kind(" ".join(match.group("kind").split()))
        return cls(kind, frozenset(match.group("modifiers").split()))

    @property
    def restriction(self):
        return next((modifier for modifier in self.modifiers if RESTRICTED_MODIFIER.fullmatch(modifier)), None)

    @property
    def is_extensible(self):
        """Subclassable: its `protected` members are API."""
        return self.kind in (Kind.CLASS, Kind.TRAIT) and not self.modifiers & {"final", "sealed", "case"}

    @property
    def can_declare_abstract_members(self):
        return self.kind is Kind.TRAIT or "abstract" in self.modifiers


def code_lines(lines):
    """Drop comments that open a line, keeping code after their closing `*/`."""
    kept = []
    is_in_block_comment = False
    comment_indent = ""
    for line in lines:
        stripped = line.strip()
        if not is_in_block_comment and stripped.startswith("/*"):
            is_in_block_comment = True
            comment_indent = line[: indentation(line)]
            stripped = stripped[2:]
        if is_in_block_comment:
            if "*/" in stripped:
                is_in_block_comment = False
                code = stripped.split("*/", 1)[1].strip()
                if code:
                    kept.append(f"{comment_indent}{code}\n")
        elif not stripped.startswith("//"):
            kept.append(line)
    return kept


def balanced_end(text, start):
    """Index just past the bracket group opening at `start`."""
    depth = 0
    for index in range(start, len(text)):
        if text[index] in "([":
            depth += 1
        elif text[index] in ")]":
            depth -= 1
            if depth == 0:
                return index + 1
    return len(text)


def type_parameters_end(text, start):
    """Index just past the `[...]` at `start`, or `start` when there is none."""
    return balanced_end(text, start) if text[start : start + 1] == "[" else start


def without_leading_annotations(text):
    text = text.lstrip()
    while annotation := ANNOTATION.match(text):
        end = annotation.end()
        if text[end : end + 1] == "(":
            end = balanced_end(text, end)
        text = text[end:].lstrip()
    return text


def restricted_constructor_heading(sig, heading_end):
    """Class `sig` with restricted constructor params as `(...)`, else None."""
    rest = sig[heading_end:].lstrip()
    name = re.match(r"[^\s\[(]+", rest)
    if not name:
        return None
    head = rest[: type_parameters_end(rest, name.end())]
    after_head = without_leading_annotations(rest[len(head) :])
    visibility = RESTRICTED_MODIFIER.match(after_head)
    if not visibility:
        return None
    parents = after_head[visibility.end() :].lstrip()
    while parents[:1] == "(":
        parents = parents[balanced_end(parents, 0) :].lstrip()
    separator = "" if parents.startswith(":") else " "
    return f"{sig[:heading_end]} {head} {visibility.group(0)} (...){separator}{parents}".rstrip()


def scan_body_opener(raw, depth):
    """Walk one line tracking paren/bracket depth, looking for the body opener.

    Returns `(depth, cut, started_params)`: the depth after the walk, the index of the `{` or `=`
    that opens the declaration's BODY outside any parameter list (`None` when the line has none),
    and whether a `(`/`[` was seen. Shared by `signature` and `with_inheritance` so a body opener
    truncates the same way wherever it shows up — on the declaration line or on a wrapped
    `extends` continuation.
    """
    started_params = False
    for k, ch in enumerate(raw):
        if ch in "([":
            depth += 1
            started_params = True
        elif ch in ")]":
            depth -= 1
        elif (
            depth == 0
            and ch == "="
            # body `=`, not `==` / `=>` / a `<=`,`>=`,`!=`,`:=` operator / a
            # `def ==`-style operator name. Cut here regardless of whether a
            # param list was seen, so `val x = List(...)` / `given x = ...` /
            # `type X = Y` don't bleed their RHS into the signature.
            and raw[k + 1 : k + 2] not in ("=", ">")
            and (k == 0 or raw[k - 1] not in "=<>!:+-*/%&|^~")
        ):
            return depth, k, started_params
        elif depth == 0 and ch == "{":
            return depth, k, started_params
    return depth, None, started_params


def signature(lines, i):
    """`(text, next_index, has_body)` of line i's declaration, cut at body."""
    out = []
    depth = 0
    started_params = False
    j = i
    while j < len(lines):
        raw = lines[j].rstrip("\n")
        depth, opener, saw_params = scan_body_opener(raw, depth)
        started_params = started_params or saw_params
        if opener is not None:
            out.append(raw[:opener].rstrip())
            return ("\n".join(out).rstrip(), j + 1, True)
        out.append(raw)
        if depth == 0:
            m = re.search(r"=(?!=|>)", raw)
            if m and not started_params:
                out[-1] = raw[: m.start()].rstrip()
                return ("\n".join(out).rstrip(), j + 1, True)
            if not raw.endswith((",", "(", "[", "+", "|", "=>")) and depth == 0 and started_params:
                return ("\n".join(out).rstrip(), j + 1, False)
            if depth == 0 and not started_params and not raw.endswith(","):
                return ("\n".join(out).rstrip(), j + 1, False)
        j += 1
    return ("\n".join(out).rstrip(), j, False)


def declaration_with_value(lines, i, indent):
    """The declaration at line i with its deeper-indented right-hand side."""
    out = [lines[i].rstrip()]
    j = i + 1
    while j < len(lines) and lines[j].strip() and indentation(lines[j]) > indent:
        out.append(lines[j].rstrip())
        j += 1
    return "\n".join(out), j


CONTINUATION = re.compile(r"^(?P<indent>\s*)(?:extends|with|derives)\b")


def with_inheritance(lines, sig, next_index, indent):
    """Append the wrapped `extends`/`with`/`derives` clause(s) of a declaration.

    Scala puts the parents after the parameter list, so a declaration whose param list fills the
    line wraps them onto the next one:

        final case class Form(code: String, message: Message, detail: Option[String] = None)
            extends OperationError

    Cutting at the parameter list drops `extends OperationError` — exactly the fact the reader came
    for (that a `Form` IS an `OperationError`). A continuation is a line indented DEEPER than the
    declaration and starting with one of those keywords; a following declaration can never look
    like that. A parent whose arguments span several lines is consumed until they balance, which
    is what the extractor already does when `extends` sits on the closing line of the param list.

    A continuation can also open the body on its own line — `extends Parent {`, or a top-level `=`.
    That opener truncates the signature exactly as it does on the declaration line: the line is cut
    before it and no further clause is picked up. Without this, `{` and the whole brace-delimited
    body bled into the cheat-sheet as if they were part of the parent clause.
    """
    while next_index < len(lines):
        candidate = lines[next_index].rstrip("\n")
        match = CONTINUATION.match(candidate)
        if not candidate.strip() or not match or len(match.group("indent")) <= indent:
            break
        depth = 0
        opened_body = False
        while next_index < len(lines):
            line = lines[next_index].rstrip("\n")
            depth, opener, _ = scan_body_opener(line, depth)
            next_index += 1
            if opener is not None:
                cut = line[:opener].rstrip()
                if cut.strip():
                    sig = sig + "\n" + cut
                opened_body = True
                break
            sig = sig + "\n" + line.rstrip()
            if depth <= 0:
                break
        # A body opener ends the declaration; `extends Foo:` opens it too. Either way there is no
        # further parent clause to pick up.
        if opened_body or sig.rstrip().endswith(":"):
            break
    return sig, next_index


def elide_parent_arguments(declaration):
    """`extends P(args)` becomes `extends P(...)`."""
    out = []
    depth = 0
    index = 0
    while index < len(declaration):
        parent = PARENT.match(declaration, index) if depth == 0 else None
        if parent and (index == 0 or not re.match(r"\w", declaration[index - 1])):
            end = type_parameters_end(declaration, parent.end())
            out.append(declaration[index:end])
            while declaration[end : end + 1] == "(":
                end = balanced_end(declaration, end)
                out.append("(...)")
            index = end
            continue
        char = declaration[index]
        depth += (char in "([") - (char in ")]")
        out.append(char)
        index += 1
    return "".join(out)


PARENT_KINDS = {Kind.CLASS, Kind.TRAIT, Kind.TYPE}
TYPE_NAME = re.compile(r"\s+(?P<name>[A-Za-z_][A-Za-z0-9_]*)")


def is_word_at(text, index, word):
    after = index + len(word)
    return (
        text.startswith(word, index)
        and (index == 0 or not re.match(r"\w", text[index - 1]))
        and not re.match(r"\w", text[after : after + 1])
    )


def keyword_at_depth_zero(text, keyword, start=0) -> Optional[int]:
    depth = 0
    for index in range(start, len(text)):
        depth += (text[index] in "([") - (text[index] in ")]")
        if depth == 0 and is_word_at(text, index, keyword):
            return index
    return None


INHERITING_KINDS = {Kind.CLASS, Kind.TRAIT, Kind.OBJECT, Kind.ENUM, Kind.CASE}
PARENT_SPELLING = re.compile(r"[A-Za-z_][A-Za-z0-9_.]*")


class ListedSignature(NamedTuple):
    text: str
    kind: Kind
    enum_name: Optional[str] = None


class HiddenParents(NamedTuple):
    simple_names: frozenset
    qualified_names: frozenset

    def __contains__(self, parent):
        spelled = PARENT_SPELLING.match(parent)
        name = spelled.group(0) if spelled else parent
        return name in (self.qualified_names if "." in name else self.simple_names)


def without_hidden_parents(declaration, hidden_parents, enum_name=None):
    extends = keyword_at_depth_zero(declaration, "extends")
    if extends is None:
        return declaration
    clause_start = extends + len("extends")
    derives = keyword_at_depth_zero(declaration, "derives", clause_start)
    clause = declaration[clause_start : len(declaration) if derives is None else derives].rstrip()
    tail = declaration[clause_start + len(clause) :]
    if clause.endswith(":"):
        clause, tail = clause[:-1], ":" + tail
    parents = []
    separator = None
    depth = 0
    piece_start = 0
    for index, char in enumerate(clause):
        depth += (char in "([") - (char in ")]")
        is_with = depth == 0 and is_word_at(clause, index, "with")
        if depth == 0 and (char == "," or is_with):
            parents.append((separator, clause[piece_start:index].strip()))
            separator = "with" if is_with else ","
            piece_start = index + (len("with") if is_with else 1)
    parents.append((separator, clause[piece_start:].strip()))
    kept = [
        (parent_separator, parent)
        for parent_separator, parent in parents
        if parent not in hidden_parents
    ]
    if len(kept) == len(parents):
        return declaration
    head = declaration[:extends].rstrip()
    # Scala enum cases implicitly extend their enclosing enum.
    if not kept or enum_name is not None and [parent for _, parent in kept] == [enum_name]:
        return head + tail
    rendered = kept[0][1] + "".join(
        f", {parent}" if parent_separator == "," else f" with {parent}"
        for parent_separator, parent in kept[1:]
    )
    return f"{head} extends {rendered}{tail}"


def indentation(declaration):
    return len(declaration) - len(declaration.lstrip())


def is_bare_extension(heading):
    """An `extension` heading that declares no member on its own line."""
    if not heading.startswith("extension"):
        return False
    rest = heading.removeprefix("extension").lstrip()
    while rest[:1] in ("[", "("):
        rest = rest[balanced_end(rest, 0) :].lstrip()
    return not rest


def without_empty_owners(entries):
    kept = []
    for entry in reversed(entries):
        declaration = entry.text
        heading = declaration.strip()
        has_members = bool(kept) and indentation(kept[-1].text) > indentation(declaration)
        is_bare_object = (
            re.match(r"(?:case\s+)?object\b", heading)
            and heading.endswith(":")
            and not re.search(r"\bextends\b", heading)
        )
        if has_members:
            kept.append(entry)
        elif not (is_bare_object or is_bare_extension(heading)):
            kept.append(entry._replace(text=declaration.rstrip().removesuffix(":")))
    return list(reversed(kept))


def source_package(path):
    with open(path) as fh:
        return ".".join(match.group("name") for match in map(PACKAGE.match, fh) if match)


def has_short_value(line, value):
    return (
        bool(UNTYPED_VAL.match(line))
        and value.count("\n") <= 1
        and sum(value.count(c) for c in "([{") == sum(value.count(c) for c in ")]}")
    )


def rendered_declaration(lines, i, match, declaration, parent):
    """`(text, next_index)` of the listed declaration at line i."""
    line = lines[i]
    kind = declaration.kind
    indent = len(match.group("indent"))
    value, after_value = declaration_with_value(lines, i, indent)
    if kind is Kind.TYPE and "=" in line or kind is Kind.VAL and has_short_value(line, value):
        return value, after_value
    sig, after_signature, has_body = signature(lines, i)
    sig, after_sig = with_inheritance(lines, sig, after_signature, indent)
    constructor_heading = kind is Kind.CLASS and restricted_constructor_heading(sig, match.end())
    if constructor_heading:
        return constructor_heading, after_sig
    is_overridable_default = (
        has_body
        and kind in (Kind.DEF, Kind.VAL, Kind.GIVEN)
        and not declaration.modifiers & {"final", "inline"}
        and parent is not None
        and parent.can_declare_abstract_members
    )
    if is_overridable_default or kind is Kind.VAL and UNTYPED_VAL.match(line):
        sig += " = …"
    return sig, after_sig


def extract(path, curated_types=None):
    with open(path) as fh:
        lines = code_lines(fh.readlines())
    sigs = []
    i = 0
    package = source_package(path)
    top_owner = None
    top_owner_name = None
    nested_owner = None
    owner_names = {0: [], 2: [None], 4: [None, None]}
    public_type_names = set()
    hidden_type_names = set()
    hidden_qualified_names = set()
    while i < len(lines):
        line = lines[i]
        m = DECL.match(line)
        indent = len(m.group("indent")) if m else None
        if indent not in (0, 2, 4):
            i += 1
            continue
        parent = {0: None, 2: top_owner, 4: nested_owner}[indent]
        declaration = Declaration.parsed(m)
        restriction = declaration.restriction
        is_subclass_api = bool(
            restriction and restriction.startswith("protected") and parent and parent.is_extensible
        )
        is_case_outside_enum = declaration.kind is Kind.CASE and (
            parent is None or parent.kind is not Kind.ENUM
        )
        is_hidden = (restriction and not is_subclass_api) or is_case_outside_enum
        if indent == 0:
            top_level_type = TOP_LEVEL_TYPE.match(line)
            is_curated = curated_types is None or (
                top_level_type is not None and top_level_type.group("name") in curated_types
            )
        else:
            is_curated = parent is not None and parent.are_members_listed
        is_listed = is_curated and not is_hidden
        is_visible = not is_hidden and (parent is None or parent.is_visible)
        declaration = declaration._replace(
            are_members_listed=is_listed and declaration.kind in PUBLIC_MEMBER_OWNERS,
            is_visible=is_visible,
        )
        declared = TYPE_NAME.match(line, m.end())
        path_names = owner_names[indent] + [declared.group("name") if declared else None]
        if declaration.kind in PARENT_KINDS and declared:
            is_visible_parent = (
                not restriction and not is_case_outside_enum and (parent is None or parent.is_visible)
            )
            (public_type_names if is_visible_parent else hidden_type_names).add(path_names[-1])
            if not is_visible_parent and None not in path_names:
                qualified = ".".join(path_names)
                hidden_qualified_names.add(qualified)
                if package:
                    hidden_qualified_names.add(f"{package}.{qualified}")
        if indent == 0:
            owner_names[2], owner_names[4] = path_names, path_names + [None]
        elif indent == 2:
            owner_names[4] = path_names
        if indent == 0:
            top_owner, nested_owner = declaration, None
            top_owner_name = top_level_type.group("name") if top_level_type else None
        elif indent == 2:
            nested_owner = declaration
        if not is_listed:
            i += 1
            continue
        sig, i = rendered_declaration(lines, i, m, declaration, parent)
        is_enum_case = declaration.kind is Kind.CASE and indent == 2
        enum_name = top_owner_name if is_enum_case else None
        sigs.append(ListedSignature(elide_parent_arguments(sig), declaration.kind, enum_name))
    # Resolves parents declared in this file only; other files' parents stay.
    hidden_parents = HiddenParents(
        frozenset(hidden_type_names - public_type_names), frozenset(hidden_qualified_names)
    )
    return [
        without_hidden_parents(entry.text, hidden_parents, entry.enum_name)
        if entry.kind in INHERITING_KINDS
        else entry.text
        for entry in without_empty_owners(sigs)
    ]


def expand_private_aliases(relative_path, declaration):
    if relative_path == "js/shell/MarcelTyrianApp.scala":
        return re.sub(r"\bAppPage\b", "Page[Any]", declaration)
    return declaration


def top_level_type_names(declarations):
    names = []
    for declaration in declarations:
        match = TOP_LEVEL_TYPE.match(declaration)
        if match and match.group("name") not in names:
            names.append(match.group("name"))
    return names


def area_assignment_errors(curated_sources, areas):
    errors = []
    area_slugs_by_source = {}
    for area in areas:
        for source in area.sources:
            area_slugs_by_source.setdefault(source, []).append(area.slug)
    for source in curated_sources:
        slugs = area_slugs_by_source.get(source, [])
        if not slugs:
            errors.append(f"framework/{source} is curated but belongs to no area; add it to AREAS")
        elif len(slugs) > 1:
            errors.append(f"framework/{source} belongs to several areas: {', '.join(slugs)}")
    for source, slugs in area_slugs_by_source.items():
        if source not in curated_sources:
            errors.append(f"area {slugs[0]} lists framework/{source}, which is not in CURATED")
    return errors


def area_budget_errors(areas, area_chars_by_slug, single_source_area_chars_by_source, budget_chars):
    errors = []
    for area in areas:
        area_chars = area_chars_by_slug[area.slug]
        if area_chars <= budget_chars:
            continue
        oversized_sources = [
            source
            for source in area.sources
            if single_source_area_chars_by_source[source] > budget_chars
        ]
        if not oversized_sources:
            errors.append(
                f"framework/api-cheatsheet/{area.slug}.md is {area_chars} chars, over the "
                f"{budget_chars}-char area budget; split area `{area.slug}` into smaller areas in "
                "framework/scripts/gen-api-cheatsheet.py"
            )
        errors.extend(
            f"framework/{source} alone renders {single_source_area_chars_by_source[source]} chars, over "
            f"the {budget_chars}-char area budget, so no area split fits it; move declarations out of "
            f"framework/{source} or deliberately raise AREA_BUDGET_CHARS in "
            "framework/scripts/gen-api-cheatsheet.py"
            for source in oversized_sources
        )
    return errors


def orphan_area_file_names(existing_file_names, expected_file_names):
    return sorted(name for name in existing_file_names if name.endswith(".md") and name not in expected_file_names)


def area_file_name(area):
    return f"{area.slug}.md"


def area_relative_path(area):
    return f"framework/api-cheatsheet/{area_file_name(area)}"


def source_api(relative_path):
    path = os.path.join(ROOT, relative_path)
    declarations = [
        expand_private_aliases(relative_path, declaration)
        for declaration in extract(path, CURATED_TYPES.get(relative_path))
    ]
    return SourceApi(source_package(path), declarations)


# App source reaches platform trait members through their companions.
PLATFORM_COMPANION_PACKAGES = {
    "StoredFileRefPlatform.scala": "marcel.entity",
    "PartialEntityViewPlatform.scala": "marcel.read",
}


def is_platform_source(source, api_by_source):
    return api_by_source[source].package == "marcel.platform"


def import_package(source, api_by_source):
    if is_platform_source(source, api_by_source):
        return PLATFORM_COMPANION_PACKAGES[os.path.basename(source)]
    return api_by_source[source].package


def area_imports(area, api_by_source):
    packages = [import_package(source, api_by_source) for source in area.sources]
    return ", ".join(f"`import {package}.*`" for package in dict.fromkeys(packages))


def render_area(area, purpose_by_source, api_by_source):
    out = [
        f"# Framework API cheat-sheet: {area.slug} (GENERATED — do not edit by hand)",
        "",
        f"_{area.purpose}_",
        "",
        f"Import: {area_imports(area, api_by_source)}",
        "",
        "Public signatures extracted by `framework/scripts/gen-api-cheatsheet.py`; private",
        "implementation aliases are expanded to their public types. The index of every area is",
        "`../API-CHEATSHEET.md`.",
        "",
    ]
    for source in area.sources:
        api = api_by_source[source]
        out.extend(
            [f"## `framework/{source}`", f"_{purpose_by_source[source]}_", "", "```scala"]
            + [f"package {api.package}", ""]
            + api.declarations
            + ["```", ""]
        )
    return "\n".join(out) + "\n"


def render_index(areas, api_by_source):
    out = [
        "# Framework API cheat-sheet (GENERATED — do not edit by hand)",
        "",
        "Public signatures of the Marcel framework API, extracted from `framework/{shared,jvm,js}`",
        "by `framework/scripts/gen-api-cheatsheet.py` into one file per area; each area fits in",
        "one read. Find the area that declares your symbol below and open only that file.",
        "`Declares:` lists type names only; find a method, given or extension (`optimisticHint`,",
        "`where`, `exhaustive`, …) by running `rg <name>` on the `api-cheatsheet/` directory next",
        "to this file.",
        "",
        "Each section opens with its source's `package` clause. Listed: public declarations, enum",
        "cases, non-opaque `type` alias right-hand sides, short untyped `val` values, and the",
        "`protected` members a subclass implements or calls; `override` members are omitted. In a",
        "trait or abstract class, a member is abstract unless it ends in ` = …` (an overridable",
        "default), is `final` or `inline`, or is a `given … with` instance. A longer untyped `val`",
        "value also shows as ` = …`. Elided as `(...)`: private constructor parameter lists and",
        "parent-constructor arguments.",
        "",
        "Handlers extend the app's skeleton classes in `jvm/Handlers.scala` (package `app`) rather",
        "than the framework handler types; command and query specs use the type aliases in the",
        "app's `shared/Entities.scala`.",
        "",
    ]
    for area in areas:
        names = top_level_type_names(
            [
                declaration
                for source in area.sources
                if not is_platform_source(source, api_by_source)
                for declaration in api_by_source[source].declarations
            ]
        )
        out.extend(
            [
                f"## `{area_relative_path(area)}`",
                area.purpose,
                "Sources: " + ", ".join(f"`{source}`" for source in area.sources),
                "Import: " + area_imports(area, api_by_source),
                "Declares: " + ", ".join(names),
                "",
            ]
        )
    return "\n".join(out)


def render_outputs():
    purpose_by_source = dict(CURATED)
    api_by_source = {source: source_api(source) for source, _ in CURATED}
    area_text_by_slug = {
        area.slug: render_area(area, purpose_by_source, api_by_source) for area in AREAS
    }
    single_source_area_chars_by_source = {
        source: len(
            render_area(area._replace(sources=(source,)), purpose_by_source, api_by_source)
        )
        for area in AREAS
        for source in area.sources
    }
    text_by_path = {INDEX_PATH: render_index(AREAS, api_by_source)}
    for area in AREAS:
        text_by_path[os.path.join(AREA_DIR, area_file_name(area))] = area_text_by_slug[area.slug]
    area_chars_by_slug = {slug: len(text) for slug, text in area_text_by_slug.items()}
    return text_by_path, area_chars_by_slug, single_source_area_chars_by_source


def existing_area_file_names():
    return os.listdir(AREA_DIR) if os.path.isdir(AREA_DIR) else []


def relative_to_repo(path):
    return os.path.relpath(path, os.path.dirname(ROOT))


def self_test():
    """Regression guard for the DECL extraction boundary. Fixtures are inline strings — a stray
    .scala fixture file under framework/ would be swept into the real scala-cli build
    (-Wconf:any:error)."""
    import tempfile

    fixture = """package marcel

def plain(x: Int): Int
inline def inlined[T](inline sel: T => Int): Int
transparent inline def transparently(name: String): Any
inline given derivedThing[A]: Thing[A]
private def hidden(x: Int): Int
private[marcel] object HiddenScoped:
  def leakedScoped: Int
protected object HiddenProtected:
  def leakedProtected: Int
private object HiddenBraced {
  def leakedBraced: Int = 1
}
private def hiddenTop: Int =
  def leakedPrivateLocal: Int = 1
  leakedPrivateLocal
def publicTop: Int =
  def leakedPublicLocal: Int = 1
  leakedPublicLocal
object PublicApi:
  private[marcel] def hiddenMember: Int = 1
  protected def protectedMember: Int = 1
  def visibleMember: Int = 1
  object Nested:
    def nestedMember: Int = 1
    private def hiddenNestedMember: Int = 1
  private[marcel] object HiddenNested:
    def leakedNestedMember: Int = 1
  object Editor:
    def apply(seed: String): Editor = new Editor(seed)
  final class Editor private (seed: String):
    def value: String = seed
    def reset(next: String): Editor
    private def hiddenEditorMember: Int = 1
  private class HiddenEditor:
    def leakedEditorMember: Int = 1
final class Restricted private (value: Int):
  def visibleRestrictedMember: Int
final case class Wrapped(code: String, message: Message, detail: Option[String] = None)
    extends Parent
final case class Chained(code: String)
    extends Parent
    with Other
    derives Codec
final case class Braced(code: String)
    extends Parent {
  def bracedMember: Int = 1
}
final case class BracedAfterChain(code: String)
    extends Parent
    with Other {
  def chainedBracedMember: Int = 2
}
final class Box[A](value: A):
  inline def member[T](inline sel: A => T, other: T): List[A]
  def plainMember: Int
enum Color:
  case Red, Green,
    Blue
  case Custom(hex: String)
  def wire: String = this match
    case Red => "red"
    case _ => "other"
def pick(x: Int): Int = x match
  case _ => 0
abstract class Port:
  protected def handle(x: Int): Int
  protected final def emit(x: Int): Unit = ()
  def overridable: Int = 1
  final def fixed: Int = 1
  private def hiddenPortMember: Int = 1
  protected trait PortHook
  class PortImpl extends PortHook
object NativePort extends Port:
  protected def handle(x: Int): Int = x
sealed trait Closed:
  def closedDefault: Int = 1
trait Capable:
  protected given capability: Cap = Cap()
  given abstractGiven: Cap
  inline def inlinedDefault(x: Int): Int = x
  def abstractDef: Int
  given concreteGiven: Cap with
    def run: Int = 1
final class Annotated[A] @scala.annotation.publicInBinary private[marcel] (
    value: A
) extends Parent:
  def annotatedMember: Int
final case class Request(raw: String):
  lazy val body: String = raw.trim
  lazy val parsed: Either[String, Int] =
    parse(body)
  private lazy val hiddenLazy: Int = 1
open class Open:
  def openMember: Int = 1
/** Doc. */ def oneLiner: Int = 1
type Alias = Map[String, Int]
opaque type Hidden = Int
object Codes:
  inline val Forbidden = "FORBIDDEN"
  val Code = Other.code
  val Wrapped =
    build("X")
  val typed: Int = 1
  val Long =
    build(
      "X"
    )
final class Data[A](private[marcel] val codec: Codec[A])
final case class Failure(code: String)
    extends Base(
      code,
      Message("x")
    )
final case class Documented(
    /** The id; `a = b` here opens no body. */
    id: String
)
object OnlyHidden:
  private[marcel] def onlyHiddenMember: Int = 1
extension (x: Int)
  private[marcel] def hiddenExtension: Int = 1
extension (x: Int) def inlineExtension: Int = x
extension [A](xs: List[A])(using Ordering[A]) def sortedInline: List[A] = xs.sorted
private[marcel] sealed trait HiddenParent
enum Signal:
  case Plain(id: Int) extends Signal, HiddenParent
  case Tagged(
      id: Int
  ) extends Signal, Visible, HiddenParent
  case Shown(id: Int) extends Signal, Visible
final case class Mixed(code: String) extends Parent with HiddenParent derives Codec
final class OnlyHiddenParent(code: String) extends HiddenParent:
  def onlyHiddenParentMember: Int
private[marcel] object Parent
private opaque type Visible = Int
object InheritsOnly extends HiddenParent
final class Qualified extends marcel.HiddenParent
object Holder:
  private trait Shared
trait Shared
final class UsesShared extends Shared
final class UsesHolderShared extends Holder.Shared
private trait Internal
final class UsesExternal extends external.Internal
object Labels:
  val label = "extends HiddenParent"
"""
    expected = [
        "def plain(x: Int): Int",
        "inline def inlined[T](inline sel: T => Int): Int",
        "transparent inline def transparently(name: String): Any",
        "inline given derivedThing[A]: Thing[A]",
        "def publicTop: Int",
        "object PublicApi:",
        "  def visibleMember: Int",
        "  object Nested:",
        "    def nestedMember: Int",
        "  object Editor:",
        "    def apply(seed: String): Editor",
        "  final class Editor private (...):",
        "    def value: String",
        "    def reset(next: String): Editor",
        "final class Restricted private (...):",
        "  def visibleRestrictedMember: Int",
        "final case class Wrapped(code: String, message: Message, detail: Option[String] = None)\n"
        "    extends Parent",
        "final case class Chained(code: String)\n    extends Parent\n    with Other\n"
        "    derives Codec",
        # a body opener on the continuation truncates it, exactly as it does on the decl line;
        # the members of that body are still listed, the same as for a `:`-opened body
        "final case class Braced(code: String)\n    extends Parent",
        "  def bracedMember: Int",
        "final case class BracedAfterChain(code: String)\n    extends Parent\n    with Other",
        "  def chainedBracedMember: Int",
        "final class Box[A](value: A):",
        "  inline def member[T](inline sel: A => T, other: T): List[A]",
        "  def plainMember: Int",
        "enum Color:",
        "  case Red, Green,\n    Blue",
        "  case Custom(hex: String)",
        "  def wire: String",
        "def pick(x: Int): Int",
        "abstract class Port:",
        "  protected def handle(x: Int): Int",
        "  protected final def emit(x: Int): Unit",
        "  def overridable: Int = …",
        "  final def fixed: Int",
        "  protected trait PortHook",
        "  class PortImpl",
        "object NativePort extends Port",
        "sealed trait Closed:",
        "  def closedDefault: Int = …",
        "trait Capable:",
        "  protected given capability: Cap = …",
        "  given abstractGiven: Cap",
        "  inline def inlinedDefault(x: Int): Int",
        "  def abstractDef: Int",
        "  given concreteGiven: Cap with",
        "    def run: Int",
        "final class Annotated[A] private[marcel] (...) extends Parent:",
        "  def annotatedMember: Int",
        "final case class Request(raw: String):",
        "  lazy val body: String",
        "  lazy val parsed: Either[String, Int]",
        "open class Open:",
        "  def openMember: Int",
        "def oneLiner: Int",
        "type Alias = Map[String, Int]",
        "opaque type Hidden",
        "object Codes:",
        '  inline val Forbidden = "FORBIDDEN"',
        "  val Code = Other.code",
        '  val Wrapped =\n    build("X")',
        "  val typed: Int",
        "  val Long = …",
        "final class Data[A](private[marcel] val codec: Codec[A])",
        "final case class Failure(code: String)\n    extends Base(...)",
        "final case class Documented(\n    id: String\n)",
        "extension (x: Int) def inlineExtension: Int",
        "extension [A](xs: List[A])(using Ordering[A]) def sortedInline: List[A]",
        "enum Signal:",
        "  case Plain(id: Int)",
        "  case Tagged(\n      id: Int\n  ) extends Signal, Visible",
        "  case Shown(id: Int) extends Signal, Visible",
        "final case class Mixed(code: String) extends Parent derives Codec",
        "final class OnlyHiddenParent(code: String):",
        "  def onlyHiddenParentMember: Int",
        "object InheritsOnly",
        "final class Qualified",
        "trait Shared",
        "final class UsesShared extends Shared",
        "final class UsesHolderShared",
        "final class UsesExternal extends external.Internal",
        "object Labels:",
        '  val label = "extends HiddenParent"',
    ]
    with tempfile.NamedTemporaryFile("w", suffix=".scala.fixture", delete=False) as fh:
        fh.write(fixture)
        path = fh.name
    try:
        got = [s.rstrip() for s in extract(path)]
        curated = extract(path, {"NativePort", "Color"})
        package = source_package(path)
    finally:
        os.unlink(path)
    assert got == expected, (
        "gen-api-cheatsheet self-test failed — DECL extraction regressed.\n"
        f"expected: {expected}\ngot:      {got}"
    )
    assert package == "marcel", package
    assert curated == [
        "enum Color:",
        "  case Red, Green,\n    Blue",
        "  case Custom(hex: String)",
        "  def wire: String",
        "object NativePort extends Port",
    ], curated
    assert (
        expand_private_aliases(
            "js/shell/MarcelTyrianApp.scala",
            "def view(model: Model[AppPage, AppState, AuthContext]): Html[AppPage]",
        )
        == "def view(model: Model[Page[Any], AppState, AuthContext]): Html[Page[Any]]"
    )
    assert expand_private_aliases("js/page/PageEffect.scala", "def keep(page: AppPage)") == (
        "def keep(page: AppPage)"
    )

    assert top_level_type_names(
        [
            "final case class Wrapped(code: String)\n    extends Parent",
            "  def member: Int",
            "object Wrapped:",
            "sealed trait Shape",
            "enum Color derives Codec:",
            "opaque type Cents",
            "type Alias[A]",
            "final class Restricted[A] private (...):",
            "def topLevel: Int",
            "given shapeCodec: Codec[Shape]",
            "extension (shape: Shape)",
        ]
    ) == ["Wrapped", "Shape", "Color", "Cents", "Alias", "Restricted"]

    areas = [Area("one", "first", ("a.scala", "b.scala")), Area("two", "second", ("b.scala", "c.scala"))]
    assert area_assignment_errors(["a.scala", "b.scala", "c.scala", "d.scala"], areas) == [
        "framework/b.scala belongs to several areas: one, two",
        "framework/d.scala is curated but belongs to no area; add it to AREAS",
    ]
    assert area_assignment_errors(["a.scala", "b.scala"], areas[:1]) == []
    assert area_assignment_errors(["a.scala"], areas[:1]) == [
        "area one lists framework/b.scala, which is not in CURATED"
    ]

    budget_areas = [
        Area("small", "fits", ("a.scala",)),
        Area("large", "splittable", ("b.scala", "c.scala")),
        Area("huge", "one source over budget", ("d.scala", "e.scala")),
    ]
    assert area_budget_errors(
        budget_areas,
        {"small": 10, "large": 11, "huge": 30},
        {"a.scala": 10, "b.scala": 6, "c.scala": 6, "d.scala": 12, "e.scala": 5},
        10,
    ) == [
        "framework/api-cheatsheet/large.md is 11 chars, over the 10-char area budget; split area "
        "`large` into smaller areas in framework/scripts/gen-api-cheatsheet.py",
        "framework/d.scala alone renders 12 chars, over the 10-char area budget, so no area split "
        "fits it; move declarations out of framework/d.scala or deliberately raise "
        "AREA_BUDGET_CHARS in framework/scripts/gen-api-cheatsheet.py",
    ]

    assert orphan_area_file_names(["model.md", "old.md", "notes.txt", "ui.md"], {"model.md", "ui.md"}) == [
        "old.md"
    ]


def check_outputs(text_by_path, orphan_names):
    stale_paths = []
    for path, generated in text_by_path.items():
        current = ""
        if os.path.exists(path):
            with open(path) as fh:
                current = fh.read()
        if current == generated:
            continue
        stale_paths.append(path)
        diff = difflib.unified_diff(
            current.splitlines(),
            generated.splitlines(),
            fromfile=relative_to_repo(path),
            tofile=f"generated {os.path.basename(path)}",
            lineterm="",
        )
        print("\n".join(list(diff)[:60]), file=sys.stderr)
    for name in orphan_names:
        print(f"framework/api-cheatsheet/{name} is not produced by the generator", file=sys.stderr)
    if stale_paths or orphan_names:
        print(
            "API cheat-sheet is stale; run framework/scripts/gen-api-cheatsheet.py",
            file=sys.stderr,
        )
        return 1
    print(f"API cheat-sheet is current (index + {len(AREAS)} areas)")
    return 0


def write_outputs(text_by_path, orphan_names):
    os.makedirs(AREA_DIR, exist_ok=True)
    for name in orphan_names:
        os.unlink(os.path.join(AREA_DIR, name))
    for path, generated in text_by_path.items():
        with open(path, "w") as fh:
            fh.write(generated)
    for path, generated in text_by_path.items():
        print(f"wrote {relative_to_repo(path)}: {len(generated)} chars")
    return 0


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument(
        "--check",
        action="store_true",
        help="fail when the index or any area file differs instead of rewriting them",
    )
    args = parser.parse_args()
    self_test()
    assignment_errors = area_assignment_errors([source for source, _ in CURATED], AREAS)
    if assignment_errors:
        print("\n".join(assignment_errors), file=sys.stderr)
        return 1
    text_by_path, area_chars_by_slug, single_source_area_chars_by_source = render_outputs()
    budget_errors = area_budget_errors(
        AREAS, area_chars_by_slug, single_source_area_chars_by_source, AREA_BUDGET_CHARS
    )
    if budget_errors:
        print("\n".join(budget_errors), file=sys.stderr)
        return 1
    orphan_names = orphan_area_file_names(
        existing_area_file_names(), {area_file_name(area) for area in AREAS}
    )
    if args.check:
        return check_outputs(text_by_path, orphan_names)
    return write_outputs(text_by_path, orphan_names)


if __name__ == "__main__":
    raise SystemExit(main())
