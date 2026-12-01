// The grammar's prelude name patterns must match lib/prelude.eu.

"use strict";

const test = require("node:test");
const assert = require("node:assert");
const fs = require("fs");
const path = require("path");
const {
  preludeNames,
  namespaceMembers,
  namePattern,
  namespacePattern,
  scmPreludeNames,
  scmNamespaceMembers,
  replaceRegion,
} = require("../scripts/generate-prelude-names.js");
const { tokenise } = require("./tokenise.js");

const REPO = path.resolve(__dirname, "..", "..", "..");
const grammar = JSON.parse(
  fs.readFileSync(path.resolve(__dirname, "..", "syntaxes", "eucalypt.tmLanguage.json"), "utf8")
);

test("prelude name patterns are generated from lib/prelude.eu", () => {
  const { functions, properties } = preludeNames(
    fs.readFileSync(path.join(REPO, "lib", "prelude.eu"), "utf8")
  );
  assert.ok(functions.includes("map") && functions.includes("then"));
  assert.ok(properties.includes("str") && properties.includes("nil"));
  assert.ok(!properties.includes("true"), "true is a language constant");
  assert.strictEqual(
    grammar.repository["prelude-function"].match,
    namePattern(functions),
    "prelude functions are stale: run node scripts/generate-prelude-names.js"
  );
  assert.strictEqual(
    grammar.repository["prelude-variable"].match,
    namePattern(properties),
    "prelude properties are stale: run node scripts/generate-prelude-names.js"
  );
});

const prelude = fs.readFileSync(path.join(REPO, "lib", "prelude.eu"), "utf8");

test("namespace members are generated from lib/prelude.eu", () => {
  const namespaces = namespaceMembers(prelude);
  assert.ok(namespaces.get("dict").properties.includes("to-list"));
  assert.ok(namespaces.get("str").functions.length > 0);
  assert.ok(namespaces.get("io").functions.includes("map-m"), "io derives monad(m)'s members");
  assert.ok(!namespaces.has("monad"), "monad(m) is a function, not a namespace");
  assert.deepStrictEqual(
    grammar.repository["prelude-namespace-member"].patterns,
    [...namespaces].map(([ns, members]) => namespacePattern(ns, members)),
    "namespace members are stale: run node scripts/generate-prelude-names.js"
  );
});

test("the tree-sitter highlight query's prelude names are generated", () => {
  const scm = fs.readFileSync(
    path.join(REPO, "editors", "tree-sitter-eucalypt", "queries", "highlights.scm"),
    "utf8"
  );
  assert.ok(scm.includes(scmPreludeNames(prelude)), "prelude names are stale in highlights.scm");
  assert.ok(scm.includes(scmNamespaceMembers(prelude)), "namespace members are stale in highlights.scm");
  assert.ok(scmPreludeNames(prelude).includes('"frequencies"'));
});

function scopesOf(line, text) {
  const token = line.find((t) => t.text === text);
  assert.ok(token, `no token ${JSON.stringify(text)}`);
  return token.scopes.join(" ");
}

test("TextMate scopes prelude names and namespace members", async () => {
  const [line] = await tokenise("x: xs frequencies dict.to-list str.split(\",\") io.map-m(f)");
  assert.match(scopesOf(line, "frequencies"), /support\.function\.prelude/);
  assert.match(scopesOf(line, "dict"), /support\.variable\.prelude/);
  assert.match(scopesOf(line, "to-list"), /support\.variable\.prelude/);
  assert.match(scopesOf(line, "split"), /support\.variable\.prelude/);
  assert.match(scopesOf(line, "map-m"), /support\.function\.prelude/);
  // A member name after something other than its namespace is not one.
  const [other] = await tokenise("y: b.to-list str.to-list");
  const members = other.filter((t) => t.text === "to-list");
  assert.strictEqual(members.length, 2);
  for (const t of members) assert.doesNotMatch(t.scopes.join(" "), /prelude/);
});

test("private helpers are not prelude names or namespaces", () => {
  const { functions, properties } = preludeNames(prelude);
  assert.ok(![...functions, ...properties].some((n) => n.startsWith("_")));
  assert.ok(![...namespaceMembers(prelude).keys()].some((n) => n.startsWith("_")));
});

test("a namespace block that does not close in column 0 is an error", () => {
  assert.throws(() => namespaceMembers("ns: { a: 1 }\nm: {\n  b: 1 }\nn: {\n  c: 1\n}\n"), /no closing/);
  assert.throws(() => namespaceMembers("ns: {\n  a: 1\n"), /no closing/);
  assert.strictEqual(namespaceMembers("ns: {\n  a: 1\n}\nb: 2\n").get("ns").properties[0], "a");
});

test("generated regions are found by whole marker lines", () => {
  // `a` is a prefix of `ab`; the regions are in either order.
  const text = "; BEGIN GENERATED ab\nold\n; END GENERATED ab\n; BEGIN GENERATED a\nold\n; END GENERATED a\n";
  const out = replaceRegion(text, "a", "new");
  assert.match(out, /GENERATED ab\nold\n/);
  assert.match(out, /BEGIN GENERATED a\n; \(scripts[^\n]*\nnew\n; END GENERATED a\n/);
  assert.throws(() => replaceRegion("; BEGIN GENERATED a\n", "a", "x"), /0 '; END GENERATED a'/);
});
