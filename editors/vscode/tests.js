// The `@test` functions of a file, for the view of tests. `klassic test` runs
// them.
const { execFile } = require("node:child_process");

// The name of each and where it is written: line and column, both from 0.
// Annotations and `def` may stand in one line or in several.
function findTests(text) {
  const found = [];
  const tests = /^[ \t]*@test\b\s*(?:@\w+(?:\([^)\n]*\))?\s*)*(?:private\s+)?def\s+([\p{L}_][\p{L}\p{N}_]*)/gmu;
  for (const match of text.matchAll(tests)) {
    const before = text.slice(0, match.index + match[0].length - match[1].length);
    const line = before.split("\n").length - 1;
    found.push({ name: match[1], line, column: before.length - before.lastIndexOf("\n") - 1 });
  }
  return found;
}

// What `klassic test` has printed of each test: `undefined` for one that
// passed, or what it said.
function readResults(output) {
  const results = new Map();
  let failed;
  for (const line of output.split(/\r?\n/)) {
    const result = /^  (ok   |FAIL ) (.+)$/.exec(line);
    if (result) {
      failed = result[1] === "ok   " ? undefined : result[2];
      results.set(result[2], failed && "");
    } else if (failed && line.startsWith("        ")) {
      results.set(failed, results.get(failed) + line.slice(8) + "\n");
    } else {
      failed = undefined;
    }
  }
  return results;
}

// Run the tests of `file`, or only those with `name` in their names.
function runTests(program, file, name, token) {
  return new Promise((resolve) => {
    const options = name ? ["--name", name] : [];
    const limit = { maxBuffer: 1 << 26 };
    const child = execFile(program, ["test", ...options, file], limit, (_, output, errors) =>
      resolve({ results: readResults(output), errors }),
    );
    token.onCancellationRequested(() => child.kill());
  });
}

function controller(vscode, program) {
  const tests = vscode.tests.createTestController("klassic", "Klassic");

  function update(document) {
    if (document.languageId !== "klassic" || document.uri.scheme !== "file") {
      return;
    }
    const id = document.uri.toString();
    const found = findTests(document.getText());
    if (found.length === 0) {
      tests.items.delete(id);
      return;
    }
    const label = vscode.workspace.asRelativePath(document.uri);
    const file = tests.items.get(id) ?? tests.createTestItem(id, label, document.uri);
    tests.items.add(file);
    file.children.replace(
      found.map(({ name, line, column }) => {
        const item = tests.createTestItem(`${id}#${name}`, name, document.uri);
        item.range = new vscode.Range(line, column, line, column + name.length);
        return item;
      }),
    );
  }

  function report(run, item, { results, errors }) {
    if (!results.has(item.label)) {
      run.errored(item, new vscode.TestMessage(errors || "The test did not run."));
      return;
    }
    const said = results.get(item.label);
    if (said === undefined) {
      run.passed(item);
      return;
    }
    const message = new vscode.TestMessage(said);
    message.location = new vscode.Location(item.uri, item.range);
    run.failed(item, message);
  }

  async function runAll(request, token) {
    const run = tests.createTestRun(request);
    const without = new Set(request.exclude);
    const all = [];
    tests.items.forEach((item) => all.push(item));
    for (const item of request.include ?? all) {
      // A file has children, and a test is one.
      const items = [];
      item.children.forEach((child) => items.push(child));
      const wanted = (items.length > 0 ? items : [item]).filter((test) => !without.has(test));
      if (token.isCancellationRequested || without.has(item) || wanted.length === 0) {
        continue;
      }
      const document = await vscode.workspace.openTextDocument(item.uri);
      await document.save();
      wanted.forEach((test) => run.started(test));
      const name = items.length > 0 ? undefined : item.label;
      const outcome = await runTests(program(), item.uri.fsPath, name, token);
      if (!token.isCancellationRequested) {
        wanted.forEach((test) => report(run, test, outcome));
      }
    }
    run.end();
  }

  tests.createRunProfile("Run", vscode.TestRunProfileKind.Run, runAll, true);
  vscode.workspace.textDocuments.forEach(update);
  return vscode.Disposable.from(
    tests,
    vscode.workspace.onDidOpenTextDocument(update),
    vscode.workspace.onDidChangeTextDocument((event) => update(event.document)),
  );
}

module.exports = { controller, findTests, readResults };
