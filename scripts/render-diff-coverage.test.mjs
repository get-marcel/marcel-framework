import assert from "node:assert/strict";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { spawnSync } from "node:child_process";
import { describe, it } from "node:test";
import { fileURLToPath } from "node:url";

import {
  formatLineRanges,
  renderDiffCoverageMarkdown,
  summarizeDiffCoverage,
} from "./render-diff-coverage.mjs";

const scriptPath = fileURLToPath(
  new URL("./render-diff-coverage.mjs", import.meta.url),
);

const reportWithTwoFiles = {
  report_name: "coverage-report/cobertura.xml",
  diff_name: "main...HEAD",
  src_stats: {
    "framework/jvm/I18nCatalogs.scala": {
      percent_covered: 100,
      violation_lines: [],
      covered_lines: [10, 11, 12],
      violations: [],
    },
    "framework/jvm/AppRunner.scala": {
      percent_covered: 50,
      violation_lines: [41, 42, 43, 60],
      covered_lines: [30, 31, 32, 33],
      violations: [],
    },
  },
  total_num_lines: 11,
  total_num_violations: 4,
  total_percent_covered: 63,
};

describe("formatLineRanges", () => {
  it("collapses consecutive lines and keeps isolated ones separate", () => {
    assert.equal(formatLineRanges([3, 1, 2, 7, 9, 10]), "1-3, 7, 9-10");
  });

  it("deduplicates repeated line numbers", () => {
    assert.equal(formatLineRanges([5, 5, 6]), "5-6");
  });

  it("renders an empty list as an empty string", () => {
    assert.equal(formatLineRanges([]), "");
  });
});

describe("summarizeDiffCoverage", () => {
  it("counts changed lines per file and orders the worst offender first", () => {
    const summary = summarizeDiffCoverage(reportWithTwoFiles);

    assert.equal(summary.changedLines, 11);
    assert.equal(summary.coveredLines, 7);
    assert.equal(summary.uncoveredLines, 4);
    assert.equal(summary.percentCovered.toFixed(2), "63.64");
    assert.deepEqual(
      summary.files.map((file) => file.path),
      ["framework/jvm/AppRunner.scala", "framework/jvm/I18nCatalogs.scala"],
    );
    assert.deepEqual(summary.files[0], {
      path: "framework/jvm/AppRunner.scala",
      changedLines: 8,
      coveredLines: 4,
      uncoveredLineNumbers: [41, 42, 43, 60],
    });
  });

  it("reports 'nothing to measure' rather than 0% when no changed line is instrumented", () => {
    const summary = summarizeDiffCoverage({
      src_stats: {},
      total_num_lines: 0,
      total_num_violations: 0,
    });

    assert.equal(summary.percentCovered, null);
    assert.deepEqual(summary.files, []);
  });

  it("rejects a report without src_stats", () => {
    assert.throws(
      () => summarizeDiffCoverage({ total_num_lines: 1 }),
      /no `src_stats` object/,
    );
  });

  it("rejects a file entry whose line lists are missing", () => {
    assert.throws(
      () =>
        summarizeDiffCoverage({
          src_stats: { "a.scala": { percent_covered: 100 } },
          total_num_lines: 0,
          total_num_violations: 0,
        }),
      /covered_lines for 'a.scala'/,
    );
  });
});

describe("renderDiffCoverageMarkdown", () => {
  it("marks a run below the threshold as failing and lists uncovered ranges", () => {
    const markdown = renderDiffCoverageMarkdown(reportWithTwoFiles, {
      title: "Coverage of changed lines",
      failUnderPercentage: 80,
    });

    assert.match(markdown, /^### Coverage of changed lines$/m);
    assert.match(markdown, /❌ \*\*63\.64%\*\* of changed lines covered \(7 \/ 11\), threshold 80\.00%\./);
    assert.match(
      markdown,
      /\| `framework\/jvm\/AppRunner\.scala` \| 8 \| 4 \| 41-43, 60 \|/,
    );
    assert.match(
      markdown,
      /\| `framework\/jvm\/I18nCatalogs\.scala` \| 3 \| 3 \| — \|/,
    );
  });

  it("marks a run at the threshold as passing", () => {
    const markdown = renderDiffCoverageMarkdown(
      {
        src_stats: {
          "a.scala": { violation_lines: [2], covered_lines: [1, 3, 4, 5] },
        },
        total_num_lines: 5,
        total_num_violations: 1,
      },
      { title: "Changed lines", failUnderPercentage: 80 },
    );

    assert.match(markdown, /✅ \*\*80\.00%\*\*/);
  });

  it("caps the file table and says how many files it dropped", () => {
    const manyFiles = Object.fromEntries(
      Array.from({ length: 23 }, (_unused, index) => [
        `file-${index}.scala`,
        { violation_lines: [index + 1], covered_lines: [] },
      ]),
    );
    const markdown = renderDiffCoverageMarkdown(
      { src_stats: manyFiles, total_num_lines: 23, total_num_violations: 23 },
      { title: "Changed lines", failUnderPercentage: 80 },
    );

    assert.equal(markdown.match(/^\| `file-/gm).length, 20);
    assert.match(markdown, /_3 further changed file\(s\) not listed\._/);
  });

  it("says nothing was measurable instead of printing an empty table", () => {
    const markdown = renderDiffCoverageMarkdown(
      { src_stats: {}, total_num_lines: 0, total_num_violations: 0 },
      { title: "Changed lines", failUnderPercentage: 80 },
    );

    assert.match(markdown, /No measurable changed lines/);
    assert.doesNotMatch(markdown, /\| File \|/);
  });
});

describe("render-diff-coverage.mjs CLI", () => {
  it("writes the markdown to --out and to stdout", () => {
    const workingDirectory = mkdtempSync(join(tmpdir(), "diff-coverage-"));
    try {
      const reportPath = join(workingDirectory, "diff-cover.json");
      const outputPath = join(workingDirectory, "diff-coverage.md");
      writeFileSync(reportPath, JSON.stringify(reportWithTwoFiles));

      const result = spawnSync(
        process.execPath,
        [
          scriptPath,
          "--report",
          reportPath,
          "--fail-under",
          "80",
          "--title",
          "Coverage of changed lines",
          "--out",
          outputPath,
        ],
        { encoding: "utf8" },
      );

      assert.equal(result.status, 0, result.stderr);
      const written = readFileSync(outputPath, "utf8");
      assert.match(written, /### Coverage of changed lines/);
      assert.match(result.stdout, /63\.64%/);
    } finally {
      rmSync(workingDirectory, { recursive: true, force: true });
    }
  });

  it("exits non-zero with a workflow error when the report is unreadable", () => {
    const result = spawnSync(
      process.execPath,
      [
        scriptPath,
        "--report",
        join(tmpdir(), "does-not-exist-diff-cover.json"),
        "--fail-under",
        "80",
        "--title",
        "Changed lines",
      ],
      { encoding: "utf8" },
    );

    assert.equal(result.status, 1);
    assert.match(result.stderr, /::error title=Changed-lines coverage report::/);
  });
});
