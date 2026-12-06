// The Insert Unicode Operator quick pick must offer every character the
// Emacs mode's input method enters (eu-qsyov: the type arrow → was missing
// from both).

"use strict";

const test = require("node:test");
const assert = require("node:assert");
const fs = require("fs");
const path = require("path");

const EDITORS = path.resolve(__dirname, "..", "..");

function quickPickLabels() {
  const source = fs.readFileSync(
    path.join(EDITORS, "vscode", "src", "extension.ts"),
    "utf8"
  );
  const table = source.match(/const UNICODE_OPERATORS[^=]*=\s*\[([\s\S]*?)\n\];/);
  assert.ok(table, "UNICODE_OPERATORS table not found in extension.ts");
  return [...table[1].matchAll(/label: "([^"]+)"/g)].map((m) => m[1]);
}

function emacsInputChars() {
  const source = fs.readFileSync(
    path.join(EDITORS, "emacs", "eucalypt-mode.el"),
    "utf8"
  );
  const rules = source.match(/\(quail-define-rules([\s\S]*?)\n\n/);
  assert.ok(rules, "quail-define-rules not found in eucalypt-mode.el");
  return [...rules[1].matchAll(/\("[^"]*"\s+\?(.)\)/gu)].map((m) => m[1]);
}

test("the quick pick offers the type arrow", () => {
  assert.ok(quickPickLabels().includes("→"));
});

test("the quick pick offers every character of the Emacs input method", () => {
  const labels = new Set(quickPickLabels());
  const chars = emacsInputChars();
  assert.ok(chars.length > 30, `only ${chars.length} quail rules found`);
  const missing = chars.filter((c) => !labels.has(c));
  assert.deepStrictEqual(missing, []);
});
