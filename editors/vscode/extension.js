// Starts `klassic lsp` and leaves the rest to it.
const { execFile } = require("node:child_process");
const vscode = require("vscode");
const { LanguageClient } = require("vscode-languageclient/node");

let client;

function program() {
  return vscode.workspace.getConfiguration("klassic").get("path") || "klassic";
}

// The client reports a server that cannot be started in its own words, so look
// before it does.
function problemWith(command) {
  return new Promise((resolve) => {
    execFile(command, ["--version"], (error) => resolve(error));
  });
}

async function complain(command) {
  const settings = "Open Settings";
  const choice = await vscode.window.showErrorMessage(
    `Cannot run \`${command}\`. Install Klassic, or set where it is.`,
    settings,
  );
  if (choice === settings) {
    await vscode.commands.executeCommand("workbench.action.openSettings", "klassic.path");
  }
}

async function start() {
  const command = program();
  if (await problemWith(command)) {
    complain(command);
    return;
  }
  client = new LanguageClient(
    "klassic",
    "Klassic",
    { command, args: ["lsp"] },
    { documentSelector: [{ language: "klassic" }] },
  );
  await client.start();
}

async function stop() {
  const running = client;
  client = undefined;
  await running?.stop();
}

// One after the other: the setting may change while the server starts.
let work = Promise.resolve();
function restart() {
  work = work.then(stop).then(start).catch((error) => console.error(error));
  return work;
}

// A task rather than text sent to a terminal: no shell has to be guessed and
// no path quoted.
async function run() {
  const document = vscode.window.activeTextEditor?.document;
  if (document?.languageId !== "klassic" || !(await document.save())) {
    return;
  }
  const folder = vscode.workspace.getWorkspaceFolder(document.uri);
  const task = new vscode.Task(
    { type: "process" },
    folder ?? vscode.TaskScope.Global,
    "run file",
    "klassic",
    new vscode.ProcessExecution(program(), [document.uri.fsPath]),
    [],
  );
  task.presentationOptions = { clear: true };
  await vscode.tasks.executeTask(task);
}

exports.activate = (context) => {
  context.subscriptions.push(
    vscode.commands.registerCommand("klassic.restart", restart),
    vscode.commands.registerCommand("klassic.run", run),
    vscode.workspace.onDidChangeConfiguration((event) => {
      if (event.affectsConfiguration("klassic.path")) {
        return restart();
      }
    }),
  );
  restart();
};

exports.deactivate = () => work.then(stop);
