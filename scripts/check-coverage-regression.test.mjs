import assert from "node:assert/strict";
import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { spawnSync } from "node:child_process";
import { describe, it } from "node:test";
import { fileURLToPath } from "node:url";

import { compareCoverage } from "./check-coverage-regression.mjs";

const metrics = [
  { label: "Statements", path: "total.statements.pct" },
  { label: "Branches", path: "total.branches.pct" },
];

describe("compareCoverage", () => {
  it("accepts increases and a drop exactly equal to the percentage-point tolerance", () => {
    const results = compareCoverage(
      { total: { statements: { pct: 81.25 }, branches: { pct: 69.5 } } },
      { total: { statements: { pct: 80 }, branches: { pct: 70 } } },
      metrics,
      0.5,
    );

    assert.deepEqual(results, [
      {
        label: "Statements",
        currentPercentage: 81.25,
        baselinePercentage: 80,
        changePercentagePoints: 1.25,
        isRegression: false,
      },
      {
        label: "Branches",
        currentPercentage: 69.5,
        baselinePercentage: 70,
        changePercentagePoints: -0.5,
        isRegression: false,
      },
    ]);
  });

  it("rejects a drop larger than the percentage-point tolerance", () => {
    const [result] = compareCoverage(
      { statementPct: 78.5 },
      { statementPct: 79.08 },
      [{ label: "Statements", path: "statementPct" }],
      0.5,
    );

    assert.equal(result.changePercentagePoints < -0.5, true);
    assert.equal(result.isRegression, true);
  });

  it("rejects a missing or non-numeric coverage metric", () => {
    assert.throws(
      () =>
        compareCoverage(
          { total: { statements: { pct: "80" } } },
          { total: { statements: { pct: 80 } } },
          [{ label: "Statements", path: "total.statements.pct" }],
          0.5,
        ),
      /missing or is not a finite number/,
    );
  });

  it("rejects coverage values outside the percentage range", () => {
    assert.throws(
      () =>
        compareCoverage(
          { statementPct: 101 },
          { statementPct: 80 },
          [{ label: "Statements", path: "statementPct" }],
          0.5,
        ),
      /between 0 and 100/,
    );
  });

  it("rejects invalid tolerance and empty metric policies", () => {
    assert.throws(
      () => compareCoverage({}, {}, metrics, -0.1),
      /non-negative finite number/,
    );
    assert.throws(
      () => compareCoverage({}, {}, [], 0.5),
      /At least one coverage metric/,
    );
  });

  it("makes a real regression fail the CLI but lets a missing baseline degrade with a warning", () => {
    const temporaryDirectory = mkdtempSync(
      join(tmpdir(), "marcel-coverage-gate-"),
    );
    const currentPath = join(temporaryDirectory, "current.json");
    const baselinePath = join(temporaryDirectory, "baseline.json");
    const missingBaselinePath = join(temporaryDirectory, "missing.json");
    const scriptPath = fileURLToPath(
      new URL("./check-coverage-regression.mjs", import.meta.url),
    );
    writeFileSync(currentPath, JSON.stringify({ statementPct: 78.5 }));
    writeFileSync(baselinePath, JSON.stringify({ statementPct: 79.08 }));

    try {
      const regression = spawnSync(
        process.execPath,
        [
          scriptPath,
          "--current",
          currentPath,
          "--baseline",
          baselinePath,
          "--max-drop-pp",
          "0.5",
          "--metric",
          "Statements=statementPct",
        ],
        { encoding: "utf8" },
      );
      assert.equal(regression.status, 1);
      assert.match(regression.stderr, /::error title=Coverage regression::/);

      const noBaseline = spawnSync(
        process.execPath,
        [
          scriptPath,
          "--current",
          currentPath,
          "--baseline",
          missingBaselinePath,
          "--max-drop-pp",
          "0.5",
          "--metric",
          "Statements=statementPct",
        ],
        { encoding: "utf8" },
      );
      assert.equal(noBaseline.status, 0);
      assert.match(
        noBaseline.stdout,
        /::warning title=Coverage gate skipped::/,
      );
    } finally {
      rmSync(temporaryDirectory, { recursive: true, force: true });
    }
  });
});
