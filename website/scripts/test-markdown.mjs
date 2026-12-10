import assert from "node:assert/strict";
import test from "node:test";
import { inspectMarkdown } from "./markdown.mjs";

test("reference links use the first definition and images are not links", () => {
  const facts = inspectMarkdown(
    "[Target][ref]\n![Picture](image.png)\n\n[ref]: first.md\n[ref]: last.md\n",
  );
  assert.deepEqual(facts.links, ["first.md"]);
});

test("indented delimiter text does not close a fence", () => {
  const unclosed = inspectMarkdown("```jazz\n    ```\n").fences[0];
  assert.equal(unclosed.closed, false);
  assert.equal(unclosed.source, "    ```");
  assert(inspectMarkdown("```jazz\n    ```\n```\n").fences[0].closed);
  assert(inspectMarkdown("```jazz\n```\n").fences[0].closed);
});

test("inline code comment openers leave following links visible", () => {
  const facts = inspectMarkdown(
    "Literal code: `<!--`.\n\n[Decision](../rfcs/accepted/0001.md)\n",
  );
  assert(!facts.visible.includes("<!--"));
  assert.deepEqual(facts.links, ["../rfcs/accepted/0001.md"]);
});

test("unmatched backticks in comments leave following headings visible", () => {
  const facts = inspectMarkdown(
    "<!-- an unmatched ` delimiter -->\n\n## Visible heading\n",
  );
  assert(!facts.visible.includes("delimiter"));
  assert.deepEqual(facts.headings, ["## Visible heading"]);
});

test("HTML openers in comments and inline code remain inert", () => {
  const facts = inspectMarkdown(
    '<!--\n<div>\n-->\n`<script type="text/plain">`\n## Visible heading\n',
  );
  assert.deepEqual(facts.headings, ["## Visible heading"]);
});

test("frontmatter and escaped HTML leave Markdown contracts visible", () => {
  for (const prefix of [
    '---\ndescription: "Writing about <script>"\n---\n',
    "Write \\<script> to display a tag.\n",
  ]) {
    const facts = inspectMarkdown(
      prefix +
        "\n## Visible heading\n\n[Link](target.md)\n\n```jazz\n42.\n```\n",
    );
    assert.deepEqual(facts.headings, ["## Visible heading"]);
    assert.deepEqual(facts.links, ["target.md"]);
    assert.deepEqual(
      facts.fences.map(({ lang }) => lang),
      ["jazz"],
    );
  }
});

test("rendered grammar code survives while comments are hidden", () => {
  const facts = inspectMarkdown(
    "<!-- hidden grammar -->\n```grammar\ncase-arm-pattern := pattern\n```\n",
  );
  assert(!facts.withCode.includes("hidden grammar"));
  assert(facts.withCode.includes("case-arm-pattern := pattern"));
});

test("CommonMark raw HTML blocks do not expose Markdown contracts", () => {
  for (const block of [
    '<script type="text/plain">\n## Hidden script\n</script>\n',
    "<?fixture\n## Hidden processing instruction\n?>\n",
    "<!DOCTYPE fixture>\n",
    "<![CDATA[\n## Hidden CDATA\n]]>\n",
    "<div>\n## Hidden block tag\n</div>\n\n",
    '<fixture data-kind="raw">\n## Hidden custom tag\n</fixture>\n\n',
  ]) {
    const facts = inspectMarkdown(block + "## Visible heading\n");
    assert(!facts.visible.includes("Hidden"));
    assert(!facts.rendered.includes("Hidden"));
    assert.deepEqual(facts.headings, ["## Visible heading"]);
  }
});

test("custom HTML blocks can follow headings without a blank line", () => {
  const facts = inspectMarkdown(
    "## Before\n<fixture>\n## Hidden content\n</fixture>\n\n## Visible heading\n",
  );
  assert(!facts.visible.includes("Hidden content"));
  assert.deepEqual(facts.headings, ["## Before", "## Visible heading"]);
});

test("list continuation indentation is not executable source", () => {
  const facts = inspectMarkdown(
    "1. Example\n\n    ```jazz\n    first.\n    \n    second.\n    ```\n",
  );
  assert.equal(facts.fences.length, 1);
  assert.equal(facts.fences[0].source, "first.\n\nsecond.");
  assert(facts.fences[0].closed);
});

test("thematic breaks do not create list containers", () => {
  for (const separator of ["- - -", "* * *"]) {
    const facts = inspectMarkdown(
      `${separator}\n  \`\`\`text\n  hidden code\n\`\`\`\n## Visible heading\n`,
    );
    assert.equal(facts.fences.length, 1);
    assert(facts.fences[0].closed);
    assert.equal(facts.fences[0].source, "hidden code");
    assert(!facts.visible.includes("hidden code"));
    assert.deepEqual(facts.headings, ["## Visible heading"]);
  }
});

test("blockquoted raw HTML does not expose example markers or fences", () => {
  const facts = inspectMarkdown(
    '> <script type="text/plain">\n> <!-- jazz-example: executable path=examples/hidden.jz -->\n> ```jazz\n> 1.\n> ```\n> </script>\n',
  );
  assert(!facts.visible.includes("examples/hidden.jz"));
  assert.equal(facts.exampleMarkers, 0);
  assert.deepEqual(facts.fences, []);
});

test("hidden attributes and escaped CSS hide contracts but visible HTML links survive", () => {
  for (const attributes of [
    "hidden",
    'aria-hidden="true"',
    'style="display: n\\6f ne !important"',
    'style="visibility: h/**/idden"',
  ]) {
    const facts = inspectMarkdown(
      `<div ${attributes}>\n\n## Hidden\n\n[Hidden](bad.md)\n\n</div>\n\n<a href="good.md?a=1&amp;b=2">Visible</a>\n`,
    );
    assert(!facts.rendered.includes("Hidden"));
    assert.deepEqual(facts.links, ["good.md?a=1&b=2"]);
    assert.deepEqual(facts.fragments, []);
  }
});

test("a hidden heading does not end a visible section", () => {
  const facts = inspectMarkdown(
    "## Decision\n\n<div hidden>\n\n## Hidden\n\n</div>\n\nKeep this decision.\n\n## Context\n\nVisible context.\n",
  );
  assert.deepEqual(facts.sections, {
    "## Decision": "Keep this decision.",
    "## Context": "Visible context.",
  });
});

test("unclosed inert elements mask their parsed content and preserve siblings", () => {
  const template = inspectMarkdown(
    "## Decision\n\n<template>\n\n<div>Hidden element</div>\n\n## Hidden heading\n\nHidden text\n",
  );
  assert.deepEqual(template.headings, ["## Decision"]);
  assert.equal(template.sections["## Decision"], "");
  assert(!template.rendered.includes("Hidden"));

  const paragraph = inspectMarkdown(
    "<p hidden>\n\nHidden text\n\n<div>Visible element</div>\n\n## Visible heading\n\nVisible text\n",
  );
  assert(!paragraph.rendered.includes("Hidden"));
  assert.deepEqual(paragraph.headings, ["## Visible heading"]);
  assert.equal(paragraph.sections["## Visible heading"], "Visible text");
});
