#!/usr/bin/env node

// Preserve the distinction between absent baselines and download failures.

import { existsSync, readFileSync, writeFileSync } from "node:fs";
import { parseArgs } from "node:util";
import { pathToFileURL } from "node:url";

function readPercentage(summary, field) {
  const value = summary?.[field];
  if (!Number.isFinite(value)) {
    throw new Error(`Coverage field '${field}' is missing or is not a number.`);
  }
  return value;
}

function formatPercentage(value) {
  return `${value.toFixed(2)}%`;
}

function formatMovement(currentPercentage, baselinePercentage) {
  if (baselinePercentage === null) return "";
  const change = currentPercentage - baselinePercentage;
  return ` (${change >= 0 ? "+" : ""}${change.toFixed(2)}pp vs main)`;
}

/**
 * @param {Readonly<{
 *   current: Readonly<Record<string, unknown>>,
 *   baseline: Readonly<Record<string, unknown>> | null,
 *   baselineLabel: string,
 *   baselineReason: string,
 *   didBaselineDownloadFail: boolean,
 *   changedLinesMarkdown: string | null,
 *   runId: string,
 *   headSha: string,
 * }>} input
 * @returns {string}
 */
export function renderCoverageComment(input) {
  const categories = [
    {
      label: "Statements",
      percentageField: "statementPct",
      coveredField: "statementsCovered",
      totalField: "statementsTotal",
    },
    {
      label: "Branches",
      percentageField: "branchPct",
      coveredField: "branchesCovered",
      totalField: "branchesTotal",
    },
  ];

  const rows = categories.map((category) => {
    const currentPercentage = readPercentage(
      input.current,
      category.percentageField,
    );
    const baselinePercentage = input.baseline
      ? readPercentage(input.baseline, category.percentageField)
      : null;
    return (
      `| ${category.label} | ${formatPercentage(currentPercentage)}` +
      `${formatMovement(currentPercentage, baselinePercentage)} | ` +
      `${input.current[category.coveredField]} / ${input.current[category.totalField]} |`
    );
  });

  const baselineNote = input.baseline
    ? `<sub>Compared against ${input.baselineLabel || "main"}.</sub>`
    : `_No baseline: ${
        input.baselineReason ||
        (input.didBaselineDownloadFail
          ? "the `main` baseline artifact was found but could not be downloaded."
          : "no `main` baseline was available for this run.")
      }_`;

  return [
    "## Coverage Report for the framework",
    "",
    input.changedLinesMarkdown ??
      "_Changed-line coverage is unavailable — `diff-cover` produced no report for this run._",
    "",
    "### Total coverage",
    "",
    "| Category | Percentage | Covered / Total |",
    "|---|---|---|",
    ...rows,
    "",
    baselineNote,
    "",
    // The workflow SHA is an ephemeral merge commit on pull_request events.
    `<sub>Generated in workflow run ${input.runId} for commit ${input.headSha.substring(0, 7)}.</sub>`,
    "",
  ].join("\n");
}

function readJsonIfPresent(path) {
  if (!path || !existsSync(path)) return null;
  return JSON.parse(readFileSync(path, "utf8"));
}

function readTextIfPresent(path) {
  if (!path || !existsSync(path)) return null;
  return readFileSync(path, "utf8").trimEnd();
}

function escapeWorkflowCommand(value) {
  return value
    .replaceAll("%", "%25")
    .replaceAll("\r", "%0D")
    .replaceAll("\n", "%0A");
}

function fail(message) {
  console.error(
    `::error title=Coverage comment::${escapeWorkflowCommand(message)}`,
  );
}

function main() {
  const { values } = parseArgs({
    options: {
      current: { type: "string" },
      baseline: { type: "string" },
      "changed-lines": { type: "string" },
      "baseline-label": { type: "string" },
      "baseline-reason": { type: "string" },
      "download-outcome": { type: "string" },
      "run-id": { type: "string" },
      "head-sha": { type: "string" },
      out: { type: "string" },
    },
    strict: true,
  });

  if (!values.current || !values.out || !values["run-id"] || !values["head-sha"]) {
    throw new Error(
      "Usage: render-coverage-comment.mjs --current PATH --out PATH --run-id ID --head-sha SHA " +
        "[--baseline PATH] [--changed-lines PATH] [--baseline-label TEXT] [--baseline-reason TEXT] [--download-outcome OUTCOME]",
    );
  }
  if (!existsSync(values.current)) {
    throw new Error(`Current coverage summary does not exist at '${values.current}'.`);
  }

  const body = renderCoverageComment({
    current: JSON.parse(readFileSync(values.current, "utf8")),
    baseline: readJsonIfPresent(values.baseline),
    baselineLabel: values["baseline-label"] ?? "",
    baselineReason: values["baseline-reason"] ?? "",
    didBaselineDownloadFail: values["download-outcome"] === "failure",
    changedLinesMarkdown: readTextIfPresent(values["changed-lines"]),
    runId: values["run-id"],
    headSha: values["head-sha"],
  });

  writeFileSync(values.out, body);
  console.log(body);
}

const invokedAsScript =
  process.argv[1] && pathToFileURL(process.argv[1]).href === import.meta.url;
if (invokedAsScript) {
  try {
    main();
  } catch (error) {
    fail(error instanceof Error ? error.message : String(error));
    process.exitCode = 1;
  }
}
