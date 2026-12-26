import assert from "node:assert/strict";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { spawnSync } from "node:child_process";
import { describe, it } from "node:test";
import { fileURLToPath } from "node:url";

import { renderCoverageComment } from "./render-coverage-comment.mjs";

const scriptPath = fileURLToPath(
  new URL("./render-coverage-comment.mjs", import.meta.url),
);

const currentSummary = {
  statementsCovered: 92979,
  statementsTotal: 115352,
  statementPct: 80.6,
  branchesCovered: 7205,
  branchesTotal: 11693,
  branchPct: 61.62,
};

const baseInput = {
  current: currentSummary,
  baseline: null,
  baselineLabel: "",
  baselineReason: "",
  didBaselineDownloadFail: false,
  changedLinesMarkdown: null,
  runId: "33209210018",
  headSha: "32dde6b0000000000000000000000000000000aa",
};

describe("renderCoverageComment", () => {
  it("shows the movement versus the baseline and names the baseline used", () => {
    const body = renderCoverageComment({
      ...baseInput,
      baseline: { ...currentSummary, statementPct: 80.1, branchPct: 62.0 },
      baselineLabel: "main @ 7daabc2 (this PR's base commit)",
    });

    assert.match(body, /\| Statements \| 80\.60% \(\+0\.50pp vs main\) \| 92979 \/ 115352 \|/);
    assert.match(body, /\| Branches \| 61\.62% \(-0\.38pp vs main\) \|/);
    assert.match(body, /Compared against main @ 7daabc2 \(this PR's base commit\)\./);
    assert.doesNotMatch(body, /No baseline/);
  });

  it("states the resolution reason when no baseline run was found", () => {
    const body = renderCoverageComment({
      ...baseInput,
      baselineReason: "No successful `ci` run on `main` still holds the artifact.",
    });

    assert.match(body, /_No baseline: No successful `ci` run on `main` still holds the artifact\._/);
  });

  it("blames the download when the artifact was found but could not be fetched", () => {
    const body = renderCoverageComment({ ...baseInput, didBaselineDownloadFail: true });

    assert.match(body, /could not be downloaded/);
  });

  it("omits the movement column content entirely without a baseline", () => {
    const body = renderCoverageComment(baseInput);

    assert.match(body, /\| Statements \| 80\.60% \| 92979 \/ 115352 \|/);
  });

  it("embeds the changed-lines section above the totals", () => {
    const body = renderCoverageComment({
      ...baseInput,
      changedLinesMarkdown: "### Coverage of changed lines\n\n✅ **90.00%**",
    });

    assert.ok(
      body.indexOf("### Coverage of changed lines") <
        body.indexOf("### Total coverage"),
    );
  });

  it("says so when diff-cover produced no changed-lines report", () => {
    const body = renderCoverageComment(baseInput);

    assert.match(body, /Changed-line coverage is unavailable/);
  });

  it("shows the PR head commit, not the ephemeral merge commit", () => {
    const body = renderCoverageComment(baseInput);

    assert.match(body, /workflow run 33209210018 for commit 32dde6b\./);
  });

  it("rejects a summary missing a percentage field", () => {
    assert.throws(
      () =>
        renderCoverageComment({
          ...baseInput,
          current: { ...currentSummary, branchPct: undefined },
        }),
      /'branchPct' is missing/,
    );
  });
});

describe("render-coverage-comment.mjs CLI", () => {
  it("writes the body to --out, tolerating absent baseline and changed-lines files", () => {
    const workingDirectory = mkdtempSync(join(tmpdir(), "coverage-comment-"));
    try {
      const currentPath = join(workingDirectory, "summary.json");
      const outputPath = join(workingDirectory, "comment.md");
      writeFileSync(currentPath, JSON.stringify(currentSummary));

      const result = spawnSync(
        process.execPath,
        [
          scriptPath,
          "--current",
          currentPath,
          "--baseline",
          join(workingDirectory, "absent-baseline.json"),
          "--changed-lines",
          join(workingDirectory, "absent-changed-lines.md"),
          "--baseline-reason",
          "artifact expired",
          "--run-id",
          "42",
          "--head-sha",
          "abcdef1234567890",
          "--out",
          outputPath,
        ],
        { encoding: "utf8" },
      );

      assert.equal(result.status, 0, result.stderr);
      assert.match(readFileSync(outputPath, "utf8"), /_No baseline: artifact expired_/);
    } finally {
      rmSync(workingDirectory, { recursive: true, force: true });
    }
  });

  it("exits non-zero with a workflow error when the current summary is missing", () => {
    const result = spawnSync(
      process.execPath,
      [
        scriptPath,
        "--current",
        join(tmpdir(), "absent-summary.json"),
        "--run-id",
        "42",
        "--head-sha",
        "abcdef1234567890",
        "--out",
        join(tmpdir(), "unused-comment.md"),
      ],
      { encoding: "utf8" },
    );

    assert.equal(result.status, 1);
    assert.match(result.stderr, /::error title=Coverage comment::/);
  });
});
