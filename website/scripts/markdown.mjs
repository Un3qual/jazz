import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { parseFragment } from "parse5";
import remarkParse from "remark-parse";
import remarkFrontmatter from "remark-frontmatter";
import { unified } from "unified";
import { withJazzSignatureMetadata } from "./jazz-signature-metadata.mjs";

const parser = unified().use(remarkParse).use(remarkFrontmatter);
const inertTags = new Set(["script", "style", "template", "textarea"]);
const bounds = (node) => [node.position.start.offset, node.position.end.offset];

function walk(node, visit, parent) {
  visit(node, parent);
  for (const child of node.children ?? []) walk(child, visit, node);
}

function mask(source, ranges) {
  const characters = source.split("");
  for (const [start, end] of ranges) {
    for (let index = start; index < end; index += 1) {
      if (!/[\r\n]/u.test(characters[index])) characters[index] = " ";
    }
  }
  return characters.join("");
}

function decodeCss(value) {
  return value.replace(
    /\\(?:([0-9a-f]{1,6})(?:\r\n|[ \t\r\n\f])?|(\r\n|[\r\n\f])|(.))/giu,
    (_, hex, newline, char) => {
      if (!hex) return newline ? "" : char;
      const code = Number.parseInt(hex, 16);
      return code === 0 || code > 0x10ffff || (code >= 0xd800 && code <= 0xdfff)
        ? "\uFFFD"
        : String.fromCodePoint(code);
    },
  );
}

function inertAttributes(attributes) {
  if (
    "hidden" in attributes ||
    attributes["aria-hidden"]?.toLowerCase() === "true"
  )
    return true;
  const style = (attributes.style ?? "").replace(/\/\*[\s\S]*?\*\//gu, "");
  return style.split(";").some((declaration) => {
    const colon = declaration.indexOf(":");
    if (colon < 0) return false;
    const property = decodeCss(declaration.slice(0, colon))
      .trim()
      .toLowerCase();
    const value = decodeCss(declaration.slice(colon + 1))
      .replace(/\s*!important\s*$/iu, "")
      .trim()
      .toLowerCase();
    return (
      (property === "display" && value === "none") ||
      (property === "visibility" && value === "hidden")
    );
  });
}

// Markdown supplies the structural ranges. HTML parsing owns attributes/entities;
// Jazz's policy excludes hidden or presentation-dependent contract content.
function htmlFacts(source) {
  const hidden = [];
  const links = [];
  const fragments = [];
  function visit(node, inert = false) {
    const attributes = Object.fromEntries(
      (node.attrs ?? []).map(({ name, value }) => [name, value]),
    );
    const suppressed =
      inert || inertTags.has(node.tagName) || inertAttributes(attributes);
    if (!suppressed) {
      if (node.tagName === "a" && attributes.href !== undefined)
        links.push(attributes.href);
      if (/^h[1-6]$/u.test(node.tagName ?? "") && attributes.id)
        fragments.push(attributes.id);
    }
    const location = node.sourceCodeLocation;
    let end = Math.max(
      location?.endOffset ?? 0,
      location?.startTag?.endOffset ?? 0,
    );
    for (const child of node.childNodes ?? []) {
      end = Math.max(end, visit(child, suppressed));
    }
    if (node.content) end = Math.max(end, visit(node.content, suppressed));
    // parse5 may end an unclosed template before its parsed content ends.
    const endOffset = location?.endTag ? location.endOffset : end;
    if (suppressed && !inert && location)
      hidden.push([location.startOffset, endOffset]);
    return endOffset;
  }
  visit(parseFragment(source, { sourceCodeLocationInfo: true }));
  return { hidden, links, fragments };
}

export function inspectMarkdown(source) {
  const tree = parser.parse(source);
  const nodes = [];
  const code = [];
  const inlineCode = [];
  const blocks = [];
  const comments = [];
  const markdownRanges = [];
  let htmlEnd = 0;
  const definitions = new Map();
  walk(tree, (node, parent) => {
    nodes.push([node, parent]);
    if (node.type === "code") code.push(bounds(node));
    if (node.type === "inlineCode") inlineCode.push(bounds(node));
    if (node.type === "yaml") blocks.push(bounds(node));
    if (node.type === "html") {
      const [start, end] = bounds(node);
      markdownRanges.push([htmlEnd, start]);
      htmlEnd = end;
      if (parent.type !== "paragraph" && parent.type !== "heading")
        blocks.push([start, end]);
      if (node.value.startsWith("<!--")) comments.push([start, end]);
    }
    if (node.type === "definition" && !definitions.has(node.identifier)) {
      definitions.set(node.identifier, node.url);
    }
  });
  // Only Markdown's HTML nodes can open elements. Preserve their source offsets.
  markdownRanges.push([htmlEnd, source.length]);
  const html = htmlFacts(mask(source, markdownRanges));
  const visible = (node) =>
    !html.hidden.some(
      ([start, end]) =>
        node.position.start.offset >= start && node.position.start.offset < end,
    );
  const text = (node) => {
    if (["html", "code", "definition", "yaml"].includes(node.type)) return "";
    if (node.children) return node.children.map(text).join("");
    return visible(node) ? (node.value ?? node.alt ?? "") : "";
  };
  const headings = [];
  const fragments = new Set(html.fragments);
  const slugCounts = new Map();
  const links = new Set(html.links);
  const fences = [];
  let exampleMarkers = 0;
  let outputMarkers = 0;
  let legacySignature = false;
  for (const [node, parent] of nodes) {
    if (!node.position || !visible(node)) continue;
    const raw = source.slice(...bounds(node));
    if (node.type === "html") {
      if (/<!--\s*jazz-example:/u.test(raw)) exampleMarkers += 1;
      if (/<!--\s*jazz-example-output:/u.test(raw)) outputMarkers += 1;
      if (/<!--\s*jazz-signature\s*-->/iu.test(raw)) legacySignature = true;
    }
    if (node.type === "heading") {
      if (parent.type === "root") headings.push(raw);
      const explicit = /\s+\{#([A-Za-z][A-Za-z0-9_.:-]*)\}\s*$/u.exec(raw);
      if (explicit) fragments.add(explicit[1]);
      else {
        const slug = text(node)
          .toLowerCase()
          .replace(/[^\p{L}\p{N}_\s-]/gu, "")
          .trim()
          .replace(/\s+/gu, "-")
          .replace(/^-+|-+$/gu, "");
        if (slug) {
          const index = slugCounts.get(slug) ?? 0;
          fragments.add(index ? `${slug}-${index}` : slug);
          slugCounts.set(slug, index + 1);
        }
      }
    }
    if (node.type === "link") links.add(node.url);
    if (node.type === "linkReference" && definitions.has(node.identifier))
      links.add(definitions.get(node.identifier));
    if (node.type !== "code") continue;
    const opener = /^(`{3,}|~{3,})/u.exec(raw);
    if (!opener) continue; // An indented code block has no fence or language.
    const lastLine = raw.slice(raw.lastIndexOf("\n") + 1);
    // Remark excludes a real closing fence from the value. Counting those
    // lines distinguishes indented delimiter text without re-parsing containers.
    const rawLines = raw.replace(/\r?\n$/u, "").split(/\r?\n/u).length;
    const closed =
      node.position.end.line > node.position.start.line &&
      (node.value === "" || rawLines === node.value.split("\n").length + 2) &&
      new RegExp(
        `(?:^|[\\s>])${opener[1][0]}{${opener[1].length},}[ \\t]*$`,
        "u",
      ).test(lastLine);
    const previous = parent.children[parent.children.indexOf(node) - 1];
    const adjacent =
      previous?.type === "html" &&
      /^\s*$/u.test(
        source.slice(previous.position.end.offset, node.position.start.offset),
      );
    const marker = adjacent ? previous.value.trim() : "";
    const example =
      /^<!--\s*jazz-example:\s*(fragment|executable\s+path=(\S+))\s*-->$/iu.exec(
        marker,
      );
    const output =
      /^<!--\s*jazz-example-output:\s*case=([A-Za-z0-9][A-Za-z0-9_-]*)\s*-->$/iu.exec(
        marker,
      );
    fences.push({
      source: node.value,
      lang: node.lang?.toLowerCase(),
      meta: node.meta ?? "",
      closed,
      signature: withJazzSignatureMetadata({}, node.meta ?? "").jazzSignature,
      example:
        closed && example
          ? { fragment: example[1] === "fragment", path: example[2] }
          : null,
      output: closed && output ? output[1] : null,
    });
  }
  const sections = {};
  for (let index = 0; index < tree.children.length; index += 1) {
    const node = tree.children[index];
    if (node.type !== "heading" || node.depth !== 2 || !visible(node)) continue;
    const end = tree.children.findIndex(
      (child, next) =>
        next > index &&
        child.type === "heading" &&
        child.depth === 2 &&
        visible(child),
    );
    sections[source.slice(...bounds(node))] = tree.children
      .slice(index + 1, end < 0 ? undefined : end)
      .map(text)
      .join("\n")
      .trim();
  }
  return {
    visible: mask(source, [
      ...blocks,
      ...comments,
      ...code,
      ...inlineCode,
      ...html.hidden,
    ]),
    rendered: mask(source, [...blocks, ...comments, ...code, ...html.hidden]),
    withCode: mask(source, [...blocks, ...comments, ...html.hidden]),
    headings,
    sections,
    fragments: [...fragments],
    links: [...links],
    fences,
    exampleMarkers,
    outputMarkers,
    legacySignature,
  };
}

async function main(args) {
  if (args[0] === "--render-cache") {
    const [, destination, ...files] = args;
    for (const file of files) {
      if (!existsSync(file)) continue;
      const facts = inspectMarkdown(readFileSync(file, "utf8"));
      for (const [mode, field] of [
        ["inline-code", "rendered"],
        ["code", "withCode"],
      ]) {
        const target = path.join(destination, mode, file);
        mkdirSync(path.dirname(target), { recursive: true });
        writeFileSync(target, facts[field]);
      }
    }
    return;
  }
  process.stdin.setEncoding("utf8");
  let input = "";
  for await (const chunk of process.stdin) input += chunk;
  const documents = JSON.parse(input);
  const results = Object.fromEntries(
    Object.entries(documents).map(([name, source]) => [
      name,
      inspectMarkdown(source),
    ]),
  );
  process.stdout.write(JSON.stringify(results));
}

if (
  process.argv[1] &&
  path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)
)
  await main(process.argv.slice(2));
