// Finds the compiler, and installs it for those who have none.
const { execFile } = require("node:child_process");
const path = require("node:path");

const scripts = "https://raw.githubusercontent.com/klassic/klassic/main";

function starts(command) {
  return new Promise((resolve) => {
    execFile(command, ["--version"], (error) => resolve(!error));
  });
}

// Where the installer puts it. An editor that was open before has a PATH
// without that directory.
function installed(platform, home) {
  const { join } = platform === "win32" ? path.win32 : path.posix;
  return join(home, ".klassic", "bin", platform === "win32" ? "klassic.exe" : "klassic");
}

// The command to use for the setting `klassic.path`, if there is one that
// starts. Somebody who has set a place means that one and no other.
async function find(setting, platform, home, works = starts) {
  const wanted = setting || "klassic";
  const places = wanted === "klassic" ? [wanted, installed(platform, home)] : [wanted];
  for (const place of places) {
    if (await works(place)) {
      return place;
    }
  }
  return undefined;
}

// The program and arguments that run the installer as the Book describes it.
function installer(platform) {
  if (platform === "win32") {
    const command = `irm ${scripts}/install.ps1 | iex`;
    return ["powershell", ["-NoProfile", "-ExecutionPolicy", "Bypass", "-Command", command]];
  }
  // Not a pipe: it would hide that the download failed.
  return ["sh", ["-c", `script="$(curl -fsSL ${scripts}/install.sh)" && sh -c "$script"`]];
}

module.exports = { find, installer };
