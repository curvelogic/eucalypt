#!/usr/bin/env node
// Regenerate the prelude name lists of both editor grammars from
// lib/prelude.eu:
//
//   - the TextMate grammar (syntaxes/eucalypt.tmLanguage.json): the
//     prelude-function, prelude-variable and prelude-namespace-member
//     patterns;
//   - the tree-sitter highlight query
//     (../tree-sitter-eucalypt/queries/highlights.scm): the regions between
//     its `; BEGIN GENERATED <name>` and `; END GENERATED <name>` lines.
//
// The LSP's symbol table (src/driver/lsp/symbol_table.rs) takes the
// prelude's top-level declarations and classifies each as a function (a
// head with parameters) or a property. The TextMate grammar mirrors that
// split: functions get support.function.prelude.eucalypt and properties
// support.variable.prelude.eucalypt. Operator and bracket declarations
// are highlighted by the grammars' operator rules instead.
//
// Namespace members (`dict.to-list`, `str.split`) are the declarations of a
// top-level property whose value is a block, plus, for a namespace built
// with `monad{...}`, the members `monad(m)` derives. They are highlighted
// only after their own namespace and a `.`: as bare names they are
// ordinary user names (`size`, `get`, `of`).
//
// Usage:
//   node scripts/generate-prelude-names.js          rewrite both grammars
//   node scripts/generate-prelude-names.js --check  exit 1 if either is stale

"use strict";

const fs = require("fs");
const path = require("path");

const REPO = path.resolve(__dirname, "..", "..", "..");
const PRELUDE = path.join(REPO, "lib", "prelude.eu");
const GRAMMAR = path.resolve(__dirname, "..", "syntaxes", "eucalypt.tmLanguage.json");
const HIGHLIGHTS = path.join(REPO, "editors", "tree-sitter-eucalypt", "queries", "highlights.scm");

// Names the grammars scope as language constants rather than as prelude
// properties.
const LANGUAGE_CONSTANTS = new Set(["true", "false", "null"]);

// A declaration head: a normal identifier (the lexer's is_normal_start /
// is_normal_continuation) followed by `:` (a property) or a parameter
// list (a function). Top-level heads start in column 0; namespace members
// are indented by two spaces.
const IDENT = "[\\p{Alphabetic}_•$?][\\p{Alphabetic}\\p{N}_$?!\\-*]*";
const FOLLOW = "(\\s*:(?![\\p{Alphabetic}_•$?'])|[(\\[{])";
const HEAD = new RegExp(`^(${IDENT})${FOLLOW}`, "u");
const MEMBER_HEAD = new RegExp(`^  (${IDENT})${FOLLOW}`, "u");

const byLength = (a, b) => b.length - a.length || a.localeCompare(b);

// Split heads into functions and properties, sorted longest first (so that
// a regex alternation tries `map-m` before `map`). Names starting with `_`
// (`__drop`, `_block`) are the prelude's private helpers, not its API, and
// are left out.
function classify(heads) {
  const functions = new Set();
  const properties = new Set();
  for (const [name, follow] of heads) {
    if (name.startsWith("_")) continue;
    if (follow.trim() === ":") {
      if (!LANGUAGE_CONSTANTS.has(name)) properties.add(name);
    } else {
      functions.add(name);
    }
  }
  // A name declared both ways keeps the first-declared kind in the LSP;
  // none currently are, but prefer the function reading if one appears.
  for (const name of functions) properties.delete(name);
  return { functions: [...functions].sort(byLength), properties: [...properties].sort(byLength) };
}

function preludeNames(source) {
  const heads = [];
  for (const line of source.split("\n")) {
    const m = HEAD.exec(line);
    if (m) heads.push([m[1], m[2]]);
  }
  return classify(heads);
}

// Top-level declarations whose value is a block opened at the end of the
// head's line (`dict: {`, `io: monad{...} {`), with the heads of their
// two-space-indented members, up to the block's closing `}` in column 0.
// A block that does not close that way (a top-level declaration, or the end
// of the file, reached first) is an error rather than a silent misreading.
function topLevelBlocks(source) {
  const blocks = [];
  let current = null;
  for (const line of source.split("\n")) {
    if (current) {
      if (/^\}/.test(line)) {
        current = null;
        continue;
      }
      if (HEAD.test(line)) {
        throw new Error(
          `lib/prelude.eu: block '${current.name}' has no closing '}' in column 0 before '${line}'`
        );
      }
      const m = MEMBER_HEAD.exec(line);
      if (m) current.heads.push([m[1], m[2]]);
      continue;
    }
    const m = HEAD.exec(line);
    if (m && /\{\s*$/.test(line)) {
      current = { name: m[1], isFunction: m[2].trim() !== ":", line, heads: [] };
      blocks.push(current);
    }
  }
  if (current) throw new Error(`lib/prelude.eu: block '${current.name}' has no closing '}' in column 0`);
  return blocks;
}

// Namespace name -> { functions, properties }, in prelude order.
function namespaceMembers(source) {
  const blocks = topLevelBlocks(source);
  const monad = blocks.find((b) => b.isFunction && b.name === "monad");
  const namespaces = new Map();
  for (const block of blocks) {
    if (block.isFunction || block.name.startsWith("_")) continue;
    const isMonad = new RegExp(`^${block.name}\\s*:\\s*monad\\s*\\{`, "u").test(block.line);
    const heads = isMonad && monad ? [...monad.heads, ...block.heads] : block.heads;
    namespaces.set(block.name, classify(heads));
  }
  return namespaces;
}

// ------------------------------------------------------------- TextMate

function escape(name) {
  return name.replace(/[?*$!.\\-]/g, (c) => "\\" + c);
}

const BEFORE = "(?<![\\p{Alphabetic}\\p{N}_$?!\\-*•.])";
const AFTER = "(?![\\p{Alphabetic}\\p{N}_$?!\\-*])";

function alternation(names) {
  return names.length ? names.map(escape).join("|") : "(?!)";
}

// Bounded by the lexer's identifier characters on both sides, and not
// preceded by '.', where a name is a block member rather than the prelude
// binding.
function namePattern(names) {
  return `${BEFORE}(?:${alternation(names)})${AFTER}`;
}

// `ns.member`, for one namespace: the namespace (1), the dot (2) and a
// function (3) or property (4) member.
function namespacePattern(namespace, { functions, properties }) {
  return {
    match: `${BEFORE}(${escape(namespace)})(\\.)(?:(${alternation(functions)})|(${alternation(properties)}))${AFTER}`,
    captures: {
      1: { name: "support.variable.prelude.eucalypt" },
      2: { name: "keyword.operator.eucalypt" },
      3: { name: "support.function.prelude.eucalypt" },
      4: { name: "support.variable.prelude.eucalypt" },
    },
  };
}

function namespaceRule(namespaces) {
  return {
    comment:
      "Generated by scripts/generate-prelude-names.js: members of prelude namespaces, after their namespace and '.'.",
    patterns: [...namespaces].map(([ns, members]) => namespacePattern(ns, members)),
  };
}

function updateGrammar(text, source) {
  const { functions, properties } = preludeNames(source);
  const grammar = JSON.parse(text);
  grammar.repository["prelude-function"].match = namePattern(functions);
  grammar.repository["prelude-variable"].match = namePattern(properties);
  grammar.repository["prelude-namespace-member"] = namespaceRule(namespaceMembers(source));
  // The namespace-member rule must be tried before the bare prelude names
  // and calls, which would otherwise take the namespace or the member.
  const patterns = grammar.repository.expression.patterns.filter(
    (p) => p.include !== "#prelude-namespace-member"
  );
  const at = patterns.findIndex((p) => p.include === "#language-constant");
  patterns.splice(at + 1, 0, { include: "#prelude-namespace-member" });
  grammar.repository.expression.patterns = patterns;
  return JSON.stringify(grammar, null, 2) + "\n";
}

// ---------------------------------------------------------- tree-sitter

// Quoted names, wrapped at about 76 columns with the given indent.
function quotedLines(names, indent) {
  const lines = [];
  let line = indent;
  for (const name of names) {
    const item = JSON.stringify(name);
    if (line.length > indent.length && line.length + 1 + item.length > 76) {
      lines.push(line);
      line = indent;
    }
    line += (line.length > indent.length ? " " : "") + item;
  }
  if (line.length > indent.length) lines.push(line);
  return lines.join("\n");
}

// Every top-level prelude name and the language constants, as keywords.
function scmPreludeNames(source) {
  const { functions, properties } = preludeNames(source);
  const names = [...LANGUAGE_CONSTANTS, ...functions, ...properties].sort();
  return [
    "((identifier) @keyword",
    "  (#any-of? @keyword",
    quotedLines(names, "    ") + "))",
  ].join("\n");
}

// One pattern per namespace: `ns.member`, matched as a whole so that a
// member name alone (a user's `size` or `get`) is not a keyword. The
// namespace and the member have captures of their own, each tested by its
// own predicate: Emacs tests a predicate on a capture of several nodes
// against one of them only. @keyword.member falls back to @keyword where a
// highlighter does not know it. Every capture is a highlight name, since
// an `@_` capture on a node would claim it and leave it unstyled.
function scmNamespaceMembers(source) {
  const patterns = [];
  for (const [ns, { functions, properties }] of namespaceMembers(source)) {
    const members = [...new Set([...functions, ...properties])].sort();
    if (!members.length) continue;
    patterns.push(
      [
        "((soup",
        "  (name (identifier) @keyword) .",
        "  (operator) @operator .",
        "  [(name (identifier) @keyword.member)",
        "   (application (name (identifier) @keyword.member))",
        "   (list_application (name (identifier) @keyword.member))",
        "   (block_application (name (identifier) @keyword.member))])",
        `  (#eq? @keyword ${JSON.stringify(ns)})`,
        '  (#eq? @operator ".")',
        "  (#any-of? @keyword.member",
        quotedLines(members, "    ") + "))",
      ].join("\n")
    );
  }
  return patterns.join("\n\n");
}

// Replace the lines between the whole marker lines `; BEGIN GENERATED
// <name>` and `; END GENERATED <name>`; each must occur exactly once, the
// END after the BEGIN.
function replaceRegion(text, name, body) {
  const lines = text.split("\n");
  const find = (marker) => {
    const at = lines.flatMap((l, i) => (l === marker ? [i] : []));
    if (at.length !== 1) {
      throw new Error(`highlights.scm has ${at.length} '${marker}' lines; expected one`);
    }
    return at[0];
  };
  const from = find(`; BEGIN GENERATED ${name}`);
  const to = find(`; END GENERATED ${name}`);
  if (to < from) throw new Error(`highlights.scm: region '${name}' ends before it begins`);
  const marker = "; (scripts/generate-prelude-names.js in editors/vscode; do not edit by hand)";
  return [...lines.slice(0, from + 1), marker, body, ...lines.slice(to)].join("\n");
}

function updateHighlights(text, source) {
  let out = replaceRegion(text, "prelude-names", scmPreludeNames(source));
  out = replaceRegion(out, "prelude-namespace-members", scmNamespaceMembers(source));
  return out;
}

// ------------------------------------------------------------------ main

function main() {
  const check = process.argv.includes("--check");
  const source = fs.readFileSync(PRELUDE, "utf8");
  const targets = [
    [GRAMMAR, updateGrammar],
    [HIGHLIGHTS, updateHighlights],
  ];
  let stale = false;
  for (const [file, update] of targets) {
    const text = fs.readFileSync(file, "utf8");
    const updated = update(text, source);
    if (updated === text) continue;
    if (check) {
      console.error(`${path.relative(REPO, file)} is out of date with lib/prelude.eu or its canonical form`);
      stale = true;
    } else {
      fs.writeFileSync(file, updated);
    }
  }
  if (stale) {
    console.error("run: node scripts/generate-prelude-names.js (in editors/vscode)");
    process.exit(1);
  }
  if (!check) {
    const { functions, properties } = preludeNames(source);
    const namespaces = namespaceMembers(source);
    console.log(
      `prelude: ${functions.length} functions, ${properties.length} properties, ` +
        `${namespaces.size} namespaces`
    );
  }
}

module.exports = {
  preludeNames,
  namespaceMembers,
  namePattern,
  namespacePattern,
  scmPreludeNames,
  scmNamespaceMembers,
  replaceRegion,
};

if (require.main === module) main();
