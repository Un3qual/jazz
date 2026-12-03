#!/usr/bin/env node
// Independent CI contracts. Script execution belongs to test-check-ci-policy.py;
// actionlint owns workflow syntax. YAML formatting and tool/cache vendors are free.
import { readFileSync, readdirSync } from "node:fs";
import { createRequire } from "node:module";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { isDeepStrictEqual } from "node:util";

const { load } = createRequire(
  new URL("../website/package.json", import.meta.url),
)("js-yaml");
const repository = path.resolve(
  path.dirname(fileURLToPath(import.meta.url)),
  "..",
);
const list = (value) =>
  value == null ? [] : Array.isArray(value) ? value : [value];
const eventsOf = (value) =>
  value && typeof value === "object" && !Array.isArray(value)
    ? Object.keys(value)
    : list(value);
const action = (step) => step.uses?.split("@")[0];
const shell = (text = "") =>
  text
    .replace(/\\\s*\n\s*/gu, " ")
    .replace(/\s+/gu, " ")
    .trim();
const expression = (text = "") =>
  String(text)
    .replace(/^\$\{\{\s*|\s*\}\}$/gu, "")
    .trim();
const timingThreshold =
  /(?:timing|benchmark).*(?:threshold|regression[_ -]?percent)|(?:threshold|regression[_ -]?percent).*(?:timing|benchmark)/iu;
const performance = [
  "cabal bench",
  "jazz-bench",
  "profile-hotspots",
  "profile-stages",
];
const extendedOnly = [
  ...performance,
  "scripts/ci/extended.sh",
  "scripts/ci/release-candidate.sh",
  "scripts/ci/determinism.sh",
  "scripts/release/build-alpha.sh",
];
const docsOnly = [
  "!README.md",
  "!docs/**",
  "!rfcs/**",
  "!.codex/**",
  "!website/**",
  "!CONTRIBUTING.md",
  "!SECURITY.md",
  "!CHANGELOG.md",
  "!RELEASING.md",
  "!.github/ISSUE_TEMPLATE/**",
  "!.github/PULL_REQUEST_TEMPLATE.md",
];

export function readWorkflows(root) {
  return Object.fromEntries(
    readdirSync(path.join(root, ".github/workflows"))
      .filter((file) => /\.ya?ml$/u.test(file))
      .sort()
      .map((file) => [
        file,
        load(readFileSync(path.join(root, ".github/workflows", file), "utf8")),
      ]),
  );
}

export function checkRepository(root) {
  const violations = [];
  const check = (condition, message) => {
    if (!condition) violations.push(message);
  };
  const equal = (actual, expected, message) =>
    check(isDeepStrictEqual(actual, expected), message);
  const reject = (text, tokens, label) => {
    for (const token of tokens)
      check(
        !shell(text).includes(token),
        `${label}: forbidden workload ${token}`,
      );
  };
  const workflows = readWorkflows(root);
  for (const [file, workflow] of Object.entries(workflows)) {
    const pr = eventsOf(workflow.on).includes("pull_request");
    for (const job of Object.values(workflow.jobs ?? {})) {
      for (const step of [job, ...(job.steps ?? [])]) {
        if (step.uses && !step.uses.startsWith("./"))
          check(
            /@[0-9a-f]{40}$/u.test(step.uses),
            `${file}: actions must use an immutable commit`,
          );
        if (action(step) === "actions/checkout") {
          equal(
            step.with?.["persist-credentials"],
            false,
            `${file}: checkout must disable persisted credentials`,
          );
          check(
            !Object.hasOwn(step.with ?? {}, "ref") &&
              !Object.hasOwn(step.with ?? {}, "repository"),
            `${file}: checkout must use the triggering repository and revision`,
          );
        }
        if (pr) {
          reject(
            step.run,
            [
              ...extendedOnly,
              "program-corpus-spec",
              "scripts/ci/main-functional.sh",
            ],
            file,
          );
          check(
            !/\bcabal\s+(?:build|test|bench|run)\b/u.test(shell(step.run)),
            `${file}: pull requests must use owned compiler entry points`,
          );
        }
      }
    }
  }

  function workflow(file, events, permissions, jobNames, cancel, groupTokens) {
    const value = workflows[file];
    check(value, `missing workflow: ${file}`);
    if (!value) return {};
    equal(
      eventsOf(value.on).sort(),
      events.sort(),
      `${file}: invalid triggers`,
    );
    equal(value.permissions, permissions, `${file}: invalid permissions`);
    equal(
      Object.keys(value.jobs ?? {}).sort(),
      jobNames.sort(),
      `${file}: invalid job topology`,
    );
    equal(
      value.concurrency?.["cancel-in-progress"],
      cancel,
      `${file}: invalid cancellation policy`,
    );
    for (const token of groupTokens)
      check(
        value.concurrency?.group?.includes(token),
        `${file}: concurrency must include ${token}`,
      );
    for (const [name, job] of Object.entries(value.jobs ?? {})) {
      check(
        !Object.hasOwn(job, "permissions"),
        `${file}/${name}: job permission overrides are forbidden`,
      );
      check(
        Number.isInteger(job["timeout-minutes"]) &&
          job["timeout-minutes"] > 0 &&
          job["timeout-minutes"] <= 720,
        `${file}/${name}: a bounded timeout is required`,
      );
      for (const scope of [value, job, ...(job.steps ?? [])]) {
        check(
          scope["continue-on-error"] === undefined ||
            scope["continue-on-error"] === false,
          `${file}/${name}: failures must propagate`,
        );
        const selectedShell = scope.shell ?? scope.defaults?.run?.shell;
        check(
          selectedShell === undefined || ["bash", "sh"].includes(selectedShell),
          `${file}/${name}: shell must preserve failure handling`,
        );
      }
    }
    return value;
  }

  function owned(job, command, label) {
    const matches = (job?.steps ?? []).filter(
      (step) => shell(step.run) === command,
    );
    equal(matches.length, 1, `${label}: must invoke ${command}`);
    const step = matches[0] ?? {};
    check(
      (step.if === undefined || expression(step.if) === "success()") &&
        job?.if === undefined,
      `${label}: verification must retain success gating`,
    );
    return step;
  }

  function uploads(job, label, expectedPath, condition, missing, provenance) {
    const steps = job?.steps ?? [];
    const found = steps.filter(
      (step) => action(step) === "actions/upload-artifact",
    );
    equal(
      found.length,
      1,
      `${label}: exactly one owned artifact upload is required`,
    );
    const step = found[0] ?? {};
    equal(
      String(step.with?.path ?? "").replace(/\/$/u, ""),
      expectedPath,
      `${label}: upload must contain only owned evidence`,
    );
    equal(expression(step.if), condition, `${label}: invalid upload condition`);
    equal(
      step.with?.["if-no-files-found"],
      missing,
      `${label}: invalid missing-evidence handling`,
    );
    check(
      Number.isInteger(step.with?.["retention-days"]) &&
        step.with["retention-days"] > 0 &&
        step.with["retention-days"] <= 90,
      `${label}: artifact retention must be bounded`,
    );
    for (const token of provenance)
      check(
        step.with?.name?.includes(token),
        `${label}: artifact name must include ${token}`,
      );
    return step;
  }

  const pr = workflow(
    "ci-pr.yml",
    ["pull_request"],
    { contents: "read", "pull-requests": "read" },
    ["changes", "docs-and-site", "compiler-fast", "pr-gate"],
    true,
    ["github.workflow", "github.event.pull_request.number"],
  );
  const changes = pr.jobs?.changes ?? {};
  const filters = (changes.steps ?? []).filter(
    (step) => action(step) === "dorny/paths-filter",
  );
  equal(filters.length, 1, "PR classification: one path filter is required");
  const filter = filters[0] ?? {};
  equal(
    filter.with?.["predicate-quantifier"],
    "every",
    "PR classification: exclusions must all apply",
  );
  const patterns = load(filter.with?.filters ?? "")?.compiler;
  equal(
    new Set(patterns),
    new Set(["**", ...docsOnly]),
    "PR classification: only documented paths may skip compiler checks",
  );
  equal(
    changes.outputs?.compiler,
    `\${{ steps.${filter.id}.outputs.compiler }}`,
    "PR classification: compiler output must come from the filter",
  );
  const docs = pr.jobs?.["docs-and-site"];
  owned(
    docs,
    "nix develop .#docs --command bash scripts/check-docs.sh",
    "PR docs",
  );
  owned(docs, "bash scripts/check-website.sh", "PR website");
  owned(docs, "python3 scripts/test-check-ci-policy.py", "PR CI tests");
  owned(docs, "node scripts/check-ci-policy.mjs", "PR CI policy");
  const fast = pr.jobs?.["compiler-fast"] ?? {};
  equal(
    list(fast.needs),
    ["changes"],
    "PR compiler: must depend on classification",
  );
  equal(
    expression(fast.if),
    "needs.changes.outputs.compiler == 'true'",
    "PR compiler: must follow path classification",
  );
  owned(
    { ...fast, if: undefined },
    "nix develop --command bash scripts/ci/fast-compiler.sh",
    "PR compiler",
  );
  const gate = pr.jobs?.["pr-gate"] ?? {};
  equal(
    new Set(list(gate.needs)),
    new Set(["changes", "docs-and-site", "compiler-fast"]),
    "PR gate: must await all checks",
  );
  equal(expression(gate.if), "always()", "PR gate: must run after failures");
  // This display name is the external branch-protection check identity.
  equal(
    gate.name,
    "Pull request gate",
    "PR gate: preserve the branch-protection check name",
  );
  equal(
    gate.steps?.length,
    1,
    "PR gate: one result assertion step is required",
  );
  const assertion = gate.steps?.[0] ?? {};
  equal(assertion.if, undefined, "PR gate: result assertions must execute");
  equal(
    assertion.env,
    {
      CHANGES_RESULT: "${{ needs.changes.result }}",
      DOCS_RESULT: "${{ needs.docs-and-site.result }}",
      COMPILER_REQUIRED: "${{ needs.changes.outputs.compiler }}",
      COMPILER_RESULT: "${{ needs.compiler-fast.result }}",
    },
    "PR gate: must bind every dependency result",
  );

  const main = workflow(
    "ci-main.yml",
    ["push", "workflow_dispatch"],
    { contents: "read" },
    ["ordinary"],
    true,
    ["github.workflow", "github.ref"],
  );
  equal(
    main.on?.push,
    { branches: ["main"] },
    "main: pushes must be restricted to main",
  );
  const ordinary = main.jobs?.ordinary;
  const run = owned(
    ordinary,
    "nix develop --command bash scripts/ci/main-functional.sh",
    "main",
  );
  check(
    ![main.env, ordinary?.env, run.env].some((env) =>
      Object.hasOwn(env ?? {}, "JAZZ_MAIN_PHASE"),
    ),
    "main: must run every ordinary phase",
  );
  equal(run.id, "ordinary", "main: expose verification outcome");
  const failure = "failure() && steps.ordinary.outcome == 'failure'";
  const collect = ordinary?.steps?.find((step) => step.id === "collect-logs");
  const clear = ordinary?.steps?.find((step) => step.id === "clear-logs");
  check(
    clear &&
      clear.if === undefined &&
      ordinary.steps.indexOf(clear) < ordinary.steps.indexOf(run),
    "main: discard cached logs before ordinary verification",
  );
  equal(
    expression(collect?.if),
    failure,
    "main: collect logs only after ordinary failure",
  );
  const mainUpload = uploads(
    ordinary,
    "main",
    "artifacts/ordinary-test-logs",
    failure,
    "ignore",
    ["github.run_id"],
  );
  check(
    ordinary?.steps?.indexOf(collect) < ordinary?.steps?.indexOf(mainUpload),
    "main: collect logs before uploading",
  );
  for (const step of ordinary?.steps ?? [])
    reject(step.run, extendedOnly, "main");

  const extended = workflow(
    "ci-extended.yml",
    ["schedule", "workflow_dispatch"],
    { contents: "read" },
    ["extended"],
    false,
    ["extended"],
  );
  check(
    extended.on?.schedule?.length === 1 &&
      /^\d+ \d+ \* \* [0-6]$/u.test(extended.on.schedule[0].cron),
    "extended: use one weekly schedule",
  );
  const extendedJob = extended.jobs?.extended;
  equal(
    extendedJob?.env?.JAZZ_ARTIFACT_ROOT,
    "artifacts/extended",
    "extended: must own its evidence root",
  );
  check(
    Boolean(extendedJob?.env?.JAZZ_BENCHMARK_LABEL),
    "extended: benchmark label is required",
  );
  const extendedRun = owned(
    extendedJob,
    "nix develop --command bash scripts/ci/extended.sh",
    "extended",
  );
  equal(extendedRun.id, "extended", "extended: expose verification outcome");
  for (const key of ["JAZZ_ARTIFACT_ROOT", "JAZZ_BENCHMARK_LABEL"])
    check(
      !Object.hasOwn(extendedRun.env ?? {}, key),
      `extended: must not override ${key}`,
    );
  uploads(extendedJob, "extended", "artifacts/extended", "always()", "warn", [
    "github.sha",
    "github.run_id",
    "github.run_attempt",
  ]);
  check(
    !timingThreshold.test(JSON.stringify(extended)),
    "extended: timings are advisory",
  );

  const release = workflow(
    "release.yml",
    ["push", "workflow_dispatch"],
    { contents: "read" },
    ["release"],
    false,
    ["github.ref", "inputs.version || github.ref_name"],
  );
  equal(
    release.on?.push,
    { tags: ["v*"] },
    "release: pushes must be version tags",
  );
  const version = release.on?.workflow_dispatch?.inputs?.version;
  check(
    version?.required === true && version.type === "string",
    "release: a version input is required",
  );
  const releaseJob = release.jobs?.release;
  const releaseRun = owned(
    releaseJob,
    "nix develop --command bash scripts/release/build-alpha.sh",
    "release",
  );
  const releaseUpload = uploads(
    releaseJob,
    "release",
    "artifacts/release/${{ env.JAZZ_RELEASE_VERSION }}",
    "",
    "error",
    ["env.JAZZ_RELEASE_VERSION", "github.sha", "github.run_id"],
  );
  check(
    releaseJob?.steps?.indexOf(releaseRun) <
      releaseJob?.steps?.indexOf(releaseUpload),
    "release: verify before uploading artifacts",
  );
  for (const step of releaseJob?.steps ?? []) {
    reject(step.run, ["gh release", "cabal upload", "npm publish"], "release");
    check(
      !/action-gh-release|actions\/create-release/u.test(step.uses ?? ""),
      "release: publication is forbidden",
    );
  }

  for (const [file, forbidden] of [
    ["fast-compiler.sh", [...extendedOnly, "program-corpus-spec"]],
    ["main-functional.sh", extendedOnly],
  ]) {
    const text = readFileSync(path.join(root, "scripts/ci", file), "utf8")
      .split("\n")
      .filter((line) => !line.trimStart().startsWith("#"))
      .join("\n");
    reject(text, forbidden, file);
  }
  check(
    !timingThreshold.test(
      readFileSync(path.join(root, "scripts/ci/extended.sh"), "utf8"),
    ),
    "extended: timings are advisory",
  );
  return [...new Set(violations)].sort();
}

if (
  process.argv[1] &&
  path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)
) {
  if (process.argv.length > 3) {
    console.error("usage: check-ci-policy.mjs [repository-root]");
    process.exitCode = 2;
  } else {
    try {
      const violations = checkRepository(
        path.resolve(process.argv[2] ?? repository),
      );
      for (const violation of violations) console.error(`FAIL: ${violation}`);
      if (!violations.length) console.log("CI policy checks passed.");
      process.exitCode = violations.length ? 1 : 0;
    } catch (error) {
      console.error(`FAIL: ${error.message}`);
      process.exitCode = 1;
    }
  }
}
