#!/usr/bin/env node

import { appendFileSync, readFileSync, writeFileSync } from "node:fs";
import { parseArgs } from "node:util";
import { pathToFileURL } from "node:url";

const maximumListedFiles = 20;

/**
 * @param {readonly number[]} lineNumbers
 * @returns {string}
 */
export function formatLineRanges(lineNumbers) {
  const sortedLines = [...new Set(lineNumbers)].sort(
    (left, right) => left - right,
  );
  const ranges = sortedLines.reduce((accumulated, lineNumber) => {
    const lastRange = accumulated.at(-1);
    if (lastRange && lineNumber === lastRange.end + 1) {
      lastRange.end = lineNumber;
      return accumulated;
    }
    accumulated.push({ start: lineNumber, end: lineNumber });
    return accumulated;
  }, []);

  return ranges
    .map((range) =>
      range.start === range.end
        ? `${range.start}`
        : `${range.start}-${range.end}`,
    )
    .join(", ");
}

function readNumber(value, description) {
  if (!Number.isFinite(value)) {
    throw new Error(`${description} is missing or is not a finite number.`);
  }
  return value;
}

function readLineNumbers(value, description) {
  if (!Array.isArray(value)) {
    throw new Error(`${description} is missing or is not an array.`);
  }
  return value.map((lineNumber) => readNumber(lineNumber, description));
}

/**
 * @param {Readonly<Record<string, unknown>>} report
 * @returns {Readonly<{
 *   changedLines: number,
 *   coveredLines: number,
 *   uncoveredLines: number,
 *   percentCovered: number | null,
 *   files: readonly Readonly<{
 *     path: string,
 *     changedLines: number,
 *     coveredLines: number,
 *     uncoveredLineNumbers: readonly number[],
 *   }>[],
 * }>}
 */
export function summarizeDiffCoverage(report) {
  if (Object(report) !== report || Array.isArray(report)) {
    throw new Error("The diff-cover report root value is not an object.");
  }
  const sourceStatistics = report.src_stats;
  if (
    Object(sourceStatistics) !== sourceStatistics || Array.isArray(sourceStatistics)
  ) {
    throw new Error("The diff-cover report has no `src_stats` object.");
  }

  const files = Object.entries(sourceStatistics)
    .map(([path, statistics]) => {
      const coveredLineNumbers = readLineNumbers(
        statistics?.covered_lines,
        `covered_lines for '${path}'`,
      );
      const uncoveredLineNumbers = readLineNumbers(
        statistics?.violation_lines,
        `violation_lines for '${path}'`,
      );
      return {
        path,
        changedLines: coveredLineNumbers.length + uncoveredLineNumbers.length,
        coveredLines: coveredLineNumbers.length,
        uncoveredLineNumbers,
      };
    })
    .sort(
      (left, right) =>
        right.uncoveredLineNumbers.length - left.uncoveredLineNumbers.length ||
        left.path.localeCompare(right.path),
    );

  const changedLines = readNumber(report.total_num_lines, "total_num_lines");
  const uncoveredLines = readNumber(
    report.total_num_violations,
    "total_num_violations",
  );
  const coveredLines = changedLines - uncoveredLines;

  return {
    changedLines,
    coveredLines,
    uncoveredLines,
    // Absence of measurable lines is distinct from 0% coverage.
    percentCovered:
      changedLines === 0 ? null : (coveredLines / changedLines) * 100,
    files,
  };
}

/**
 * @param {Readonly<Record<string, unknown>>} report
 * @param {Readonly<{ title: string, failUnderPercentage: number }>} options
 * @returns {string}
 */
export function renderDiffCoverageMarkdown(report, options) {
  const summary = summarizeDiffCoverage(report);
  const heading = `### ${options.title}`;

  if (summary.percentCovered === null) {
    return [
      heading,
      "",
      "_No measurable changed lines — this PR changed no instrumented code._",
      "",
    ].join("\n");
  }

  const isPassing = summary.percentCovered >= options.failUnderPercentage;
  const listedFiles = summary.files.slice(0, maximumListedFiles);
  const droppedFileCount = summary.files.length - listedFiles.length;

  return [
    heading,
    "",
    `${isPassing ? "✅" : "❌"} **${summary.percentCovered.toFixed(2)}%** of changed lines covered ` +
      `(${summary.coveredLines} / ${summary.changedLines}), threshold ${options.failUnderPercentage.toFixed(2)}%.`,
    "",
    "| File | Changed | Covered | Uncovered lines |",
    "|---|---:|---:|---|",
    ...listedFiles.map(
      (file) =>
        `| \`${file.path}\` | ${file.changedLines} | ${file.coveredLines} | ${
          file.uncoveredLineNumbers.length === 0
            ? "—"
            : formatLineRanges(file.uncoveredLineNumbers)
        } |`,
    ),
    ...(droppedFileCount > 0
      ? ["", `_${droppedFileCount} further changed file(s) not listed._`]
      : []),
    "",
  ].join("\n");
}

function escapeWorkflowCommand(value) {
  return value
    .replaceAll("%", "%25")
    .replaceAll("\r", "%0D")
    .replaceAll("\n", "%0A");
}

function fail(message) {
  console.error(
    `::error title=Changed-lines coverage report::${escapeWorkflowCommand(message)}`,
  );
}

function main() {
  const { values } = parseArgs({
    options: {
      report: { type: "string" },
      "fail-under": { type: "string" },
      title: { type: "string" },
      out: { type: "string" },
    },
    strict: true,
  });

  if (!values.report || !values["fail-under"] || !values.title) {
    throw new Error(
      "Usage: render-diff-coverage.mjs --report PATH --fail-under NUMBER --title TEXT [--out PATH]",
    );
  }

  const failUnderPercentage = Number(values["fail-under"]);
  if (!Number.isFinite(failUnderPercentage)) {
    throw new Error(`--fail-under '${values["fail-under"]}' is not a number.`);
  }

  const report = JSON.parse(readFileSync(values.report, "utf8"));
  const markdown = renderDiffCoverageMarkdown(report, {
    title: values.title,
    failUnderPercentage,
  });

  if (values.out) writeFileSync(values.out, markdown);
  console.log(markdown);

  const stepSummaryPath = process.env.GITHUB_STEP_SUMMARY;
  if (stepSummaryPath) appendFileSync(stepSummaryPath, markdown);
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
