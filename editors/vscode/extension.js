// Starts `klassic lsp` and `klassic dap`, and leaves the rest to them.
const os = require("node:os");
const vscode = require("vscode");
const { LanguageClient } = require("vscode-languageclient/node");
const { find, installer } = require("./install");
const tests = require("./tests");

let client;
// The compiler that was found when the server was started.
let found;

function setting() {
  return vscode.workspace.getConfiguration("klassic").get("path") || "klassic";
}

function program() {
  return found ?? setting();
}

async function complain() {
  const install = "Install Klassic";
  const settings = "Open Settings";
  const choice = await vscode.window.showErrorMessage(
    `Cannot run \`${setting()}\`. Install Klassic, or set where it is.`,
    install,
    settings,
  );
  if (choice === install) {
    await installKlassic();
  } else if (choice === settings) {
    await vscode.commands.executeCommand("workbench.action.openSettings", "klassic.path");
  }
}

// In a terminal, where one sees what it does.
async function installKlassic() {
  const task = new vscode.Task(
    { type: "process" },
    vscode.TaskScope.Global,
    "install",
    "klassic",
    new vscode.ProcessExecution(...installer(process.platform)),
    [],
  );
  const ended = new Promise((resolve) => {
    const listener = vscode.tasks.onDidEndTaskProcess((event) => {
      if (event.execution.task.name === "install" && event.execution.task.source === "klassic") {
        listener.dispose();
        resolve(event.exitCode);
      }
    });
  });
  await vscode.tasks.executeTask(task);
  if ((await ended) === 0) {
    await restart();
  }
}

async function start() {
  found = await find(setting(), process.platform, os.homedir());
  if (!found) {
    complain();
    return;
  }
  client = new LanguageClient(
    "klassic",
    "Klassic",
    { command: found, args: ["lsp"] },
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

// The file in the editor, as it is there.
async function savedFile() {
  const document = vscode.window.activeTextEditor?.document;
  const saved = document?.languageId === "klassic" && (await document.save());
  return saved ? document.uri : undefined;
}

// A task rather than text sent to a terminal: no shell has to be guessed and
// no path quoted.
async function runInTerminal(name, options) {
  const file = await savedFile();
  if (!file) {
    return;
  }
  const folder = vscode.workspace.getWorkspaceFolder(file);
  const task = new vscode.Task(
    { type: "process" },
    folder ?? vscode.TaskScope.Global,
    name,
    "klassic",
    new vscode.ProcessExecution(program(), [...options, file.fsPath]),
    [],
  );
  task.presentationOptions = { clear: true };
  await vscode.tasks.executeTask(task);
}

const thisFile = {
  type: "klassic",
  request: "launch",
  name: "Debug Klassic file",
  program: "${file}",
};

async function debug() {
  const file = await savedFile();
  if (file) {
    const folder = vscode.workspace.getWorkspaceFolder(file);
    await vscode.debug.startDebugging(folder, { ...thisFile, program: file.fsPath });
  }
}

const debugConfigurations = {
  // Without a `launch.json`, F5 debugs the file in the editor.
  resolveDebugConfiguration(folder, configuration) {
    const known = configuration.type ? configuration : thisFile;
    const cwd = folder ? "${workspaceFolder}" : "${fileDirname}";
    return { cwd, ...known };
  },
};

const debugAdapters = {
  createDebugAdapterDescriptor(session) {
    const wanted = session.configuration.debugger;
    const options = wanted ? ["--with", wanted] : [];
    return new vscode.DebugAdapterExecutable(program(), ["dap", ...options]);
  },
};

exports.activate = (context) => {
  context.subscriptions.push(
    vscode.commands.registerCommand("klassic.restart", restart),
    vscode.commands.registerCommand("klassic.install", installKlassic),
    vscode.commands.registerCommand("klassic.run", () => runInTerminal("run file", [])),
    vscode.commands.registerCommand("klassic.profile", () =>
      runInTerminal("profile file", ["profile"]),
    ),
    vscode.commands.registerCommand("klassic.debug", debug),
    vscode.debug.registerDebugConfigurationProvider("klassic", debugConfigurations),
    vscode.debug.registerDebugAdapterDescriptorFactory("klassic", debugAdapters),
    tests.controller(vscode, program),
    vscode.workspace.onDidChangeConfiguration((event) => {
      if (event.affectsConfiguration("klassic.path")) {
        return restart();
      }
    }),
  );
  restart();
};

exports.deactivate = () => work.then(stop);
