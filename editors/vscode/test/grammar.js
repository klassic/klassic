// Tokenizes Klassic sources with the grammar, as the editor would.
const assert = require("node:assert");
const fs = require("node:fs");
const path = require("node:path");
const oniguruma = require("vscode-oniguruma");
const { Registry, INITIAL, parseRawGrammar } = require("vscode-textmate");

const root = path.join(__dirname, "../../..");
const file = path.join(__dirname, "../syntaxes/klassic.tmLanguage.json");

function* sources(directory) {
  for (const entry of fs.readdirSync(directory, { withFileTypes: true })) {
    const at = path.join(directory, entry.name);
    if (entry.isDirectory()) yield* sources(at);
    else if (entry.name.endsWith(".kl")) yield at;
  }
}

async function main() {
  await oniguruma.loadWASM(fs.readFileSync(require.resolve("vscode-oniguruma/release/onig.wasm")));
  const registry = new Registry({
    onigLib: Promise.resolve({
      createOnigScanner: (patterns) => new oniguruma.OnigScanner(patterns),
      createOnigString: (text) => new oniguruma.OnigString(text),
    }),
    loadGrammar: async () => parseRawGrammar(fs.readFileSync(file, "utf8"), file),
  });
  const grammar = await registry.loadGrammar("source.klassic");

  // Text -> its innermost scope, for one line.
  const scopes = (line) =>
    grammar
      .tokenizeLine(line, INITIAL)
      .tokens.map((token) => [line.slice(token.startIndex, token.endIndex), token.scopes.at(-1)])
      .filter(([text]) => text.trim() !== "");
  const expect = (line, text, scope) => {
    const found = scopes(line).filter(([token]) => token.trim() === text);
    assert(found.some(([, name]) => name.startsWith(scope)), `${line}: \`${text}\` is ${JSON.stringify(found)}`);
  };
  expect("def twice(x: Int) = x * 2L", "twice", "entity.name.function");
  expect("export {", "export", "storage.modifier");
  expect("export def value(): Int = 1", "export", "storage.modifier");
  expect("val n = p?.name ?? 0", "??", "keyword.operator");
  expect("val n = p?.name ?? 0", "?.", "keyword.operator");
  expect("def twice(x: Int) = x * 2L", "Int", "support.type");
  expect("def twice(x: Int) = x * 2L", "2L", "constant.numeric");
  for (const literal of ["100B", "0B", "100BY", "0b0110_0100B", "0b11BY", "0x1B"]) {
    expect(`val b = ${literal}`, literal, "constant.numeric");
  }
  expect("1.5e-3F + x", "1.5e-3F", "constant.numeric");
  expect("record Point { x: Int }", "Point", "entity.name.type");
  expect("#Point(1, 2)", "Point", "entity.name.type");
  expect("Map#get(m, k)", "get", "support.function");
  expect("import std.list.{map}", "std.list", "entity.name.namespace");
  expect("xs match { case Some(v) => v }", "match", "keyword.control");
  expect("using (val f = openFile(path)) { f.readAll() }", "using", "keyword.control");
  expect("{ work() } finally { clean() }", "finally", "keyword.control");
  expect("{ work() } cleanup { clean() }", "cleanup", "keyword.control");
  expect('"a #{if(b) "c" else {d}} e"', "if", "keyword.control");
  expect('"a #{if(b) "c" else {d}} e"', "e", "string.quoted");
  expect('"""a "b" #{if(c) d} e""" + 0b10', "if", "keyword.control");
  expect('"""a "b" #{if(c) d} e""" + 0b10', "0b10", "constant.numeric");
  expect('"\\u3042"', "\\u3042", "constant.character.escape");
  expect("/* a /* b */ c */ val", "c", "comment.block");
  expect("/* a /* b */ c */ val", "val", "storage.type");
  expect("@test def f() = 1", "test", "entity.name.function.decorator");
  expect("matches(a, b)", "matches", "entity.name.function");
  expect("val a' = 1", "val", "storage.type");
  expect("val x: List<'a> = y", "'a", "variable.parameter.type");

  let count = 0;
  for (const directory of ["stdlib", "examples", "tests/native-programs"]) {
    for (const source of sources(path.join(root, directory))) {
      let stack = INITIAL;
      fs.readFileSync(source, "utf8").split(/\r?\n/).forEach((line, index) => {
        const result = grammar.tokenizeLine(line, stack);
        stack = result.ruleStack;
        for (const token of result.tokens) {
          assert(!token.scopes.at(-1).startsWith("invalid"), `${source}:${index + 1}: ${line}`);
        }
      });
      // A string or comment that is still open means that one was misread.
      assert.strictEqual(stack.depth, 1, `${source} ends inside something`);
      count += 1;
    }
  }
  console.log(`${count} files`);
}

main().catch((error) => {
  console.error(error.message);
  process.exit(1);
});
