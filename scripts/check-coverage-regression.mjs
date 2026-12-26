#!/usr/bin/env node

import { appendFileSync, existsSync, readFileSync } from "node:fs";
import { parseArgs } from "node:util";
import { pathToFileURL } from "node:url";

const percentagePointEpsilon = 1e-9;

function isNonEmptyString(value) {
  const boxedValue = Object(value);
  return boxedValue !== value && boxedValue instanceof String && value.length > 0;
}

function metricValue(summary, metricPath) {
  const value = metricPath
    .split(".")
    .reduce(
      (candidate, segment) =>
        Object(candidate) === candidate
          ? candidate[segment]
          : undefined,
      summary,
    );

  if (!Number.isFinite(value)) {
    throw new Error(
      `Coverage metric '${metricPath}' is missing or is not a finite number.`,
    );
  }
  if (value < 0 || value > 100) {
    throw new Error(
      `Coverage metric '${metricPath}' must be between 0 and 100; found ${value}.`,
    );
  }
  return value;
}

/**
 * @param {Readonly<Record<string, unknown>>} currentSummary
 * @param {Readonly<Record<string, unknown>>} baselineSummary
 * @param {readonly Readonly<{ label: string, path: string }>} metricDefinitions
 * @param {number} maximumDropPercentagePoints
 * @returns {readonly Readonly<{
 *   label: string,
 *   currentPercentage: number,
 *   baselinePercentage: number,
 *   changePercentagePoints: number,
 *   isRegression: boolean,
 * }>[]}
 */
export function compareCoverage(
  currentSummary,
  baselineSummary,
  metricDefinitions,
  maximumDropPercentagePoints,
) {
  if (
    !Number.isFinite(maximumDropPercentagePoints) ||
    maximumDropPercentagePoints < 0
  ) {
    throw new Error(
      "Maximum coverage drop must be a non-negative finite number.",
    );
  }
  if (!Array.isArray(metricDefinitions) || metricDefinitions.length === 0) {
    throw new Error("At least one coverage metric is required.");
  }

  return metricDefinitions.map(({ label, path }) => {
    if (!isNonEmptyString(label) || !isNonEmptyString(path)) {
      throw new Error(
        "Each coverage metric requires a non-empty label and path.",
      );
    }

    const currentPercentage = metricValue(currentSummary, path);
    const baselinePercentage = metricValue(baselineSummary, path);
    const changePercentagePoints = currentPercentage - baselinePercentage;
    const dropPercentagePoints = -changePercentagePoints;

    return {
      label,
      currentPercentage,
      baselinePercentage,
      changePercentagePoints,
      isRegression:
        dropPercentagePoints - maximumDropPercentagePoints >
        percentagePointEpsilon,
    };
  });
}

function parseMetricDefinition(rawDefinition) {
  const separatorIndex = rawDefinition.indexOf("=");
  if (separatorIndex <= 0 || separatorIndex === rawDefinition.length - 1) {
    throw new Error(
      `Invalid metric '${rawDefinition}'; expected LABEL=JSON.PATH.`,
    );
  }
  return {
    label: rawDefinition.slice(0, separatorIndex),
    path: rawDefinition.slice(separatorIndex + 1),
  };
}

function readSummary(summaryPath, description) {
  try {
    const parsed = JSON.parse(readFileSync(summaryPath, "utf8"));
    if (
      Object(parsed) !== parsed || Array.isArray(parsed)
    ) {
      throw new Error("the root value is not an object");
    }
    return parsed;
  } catch (error) {
    throw new Error(
      `Cannot read ${description} coverage summary at '${summaryPath}': ${error.message}`,
    );
  }
}

function formatPercentage(value) {
  return `${value.toFixed(2)}%`;
}

function formatChange(value) {
  const sign = value >= 0 ? "+" : "";
  return `${sign}${value.toFixed(2)}pp`;
}

function reportResults(results, maximumDropPercentagePoints) {
  const lines = [
    "### Coverage regression gate",
    "",
    `Maximum accepted drop: ${maximumDropPercentagePoints.toFixed(2)} percentage points per category.`,
    "",
    "| Category | Main | PR | Change | Result |",
    "|---|---:|---:|---:|---|",
    ...results.map(
      (result) =>
        `| ${result.label} | ${formatPercentage(result.baselinePercentage)} | ${formatPercentage(result.currentPercentage)} | ${formatChange(result.changePercentagePoints)} | ${result.isRegression ? "Fail" : "Pass"} |`,
    ),
    "",
  ];
  const markdown = lines.join("\n");
  console.log(markdown);

  const stepSummaryPath = process.env.GITHUB_STEP_SUMMARY;
  if (stepSummaryPath) appendFileSync(stepSummaryPath, markdown);
}

function escapeWorkflowCommand(value) {
  return value
    .replaceAll("%", "%25")
    .replaceAll("\r", "%0D")
    .replaceAll("\n", "%0A");
}

function warn(message) {
  console.log(
    `::warning title=Coverage gate skipped::${escapeWorkflowCommand(message)}`,
  );
}

function fail(message) {
  console.error(
    `::error title=Coverage regression::${escapeWorkflowCommand(message)}`,
  );
}

function main() {
  const { values } = parseArgs({
    options: {
      current: { type: "string" },
      baseline: { type: "string" },
      metric: { type: "string", multiple: true },
      "max-drop-pp": { type: "string" },
    },
    strict: true,
  });

  if (
    !values.current ||
    !values.baseline ||
    !values.metric ||
    !values["max-drop-pp"]
  ) {
    throw new Error(
      "Usage: check-coverage-regression.mjs --current PATH --baseline PATH " +
        "--max-drop-pp NUMBER --metric LABEL=JSON.PATH [--metric ...]",
    );
  }

  if (!existsSync(values.baseline)) {
    warn(
      `No main coverage baseline exists at '${values.baseline}'; the PR regression comparison cannot run.`,
    );
    return;
  }
  if (!existsSync(values.current)) {
    throw new Error(
      `Current coverage summary does not exist at '${values.current}'.`,
    );
  }

  const maximumDropPercentagePoints = Number(values["max-drop-pp"]);
  const metricDefinitions = values.metric.map(parseMetricDefinition);
  const currentSummary = readSummary(values.current, "current");
  const baselineSummary = readSummary(values.baseline, "main");
  const results = compareCoverage(
    currentSummary,
    baselineSummary,
    metricDefinitions,
    maximumDropPercentagePoints,
  );

  reportResults(results, maximumDropPercentagePoints);
  const regressions = results.filter((result) => result.isRegression);
  for (const regression of regressions) {
    fail(
      `${regression.label} coverage fell ${(-regression.changePercentagePoints).toFixed(2)} percentage points ` +
        `(main ${formatPercentage(regression.baselinePercentage)}, PR ${formatPercentage(regression.currentPercentage)}); ` +
        `the maximum accepted drop is ${maximumDropPercentagePoints.toFixed(2)}pp.`,
    );
  }
  if (regressions.length > 0) process.exitCode = 1;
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
