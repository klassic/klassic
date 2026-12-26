// Which compiler `install.js` finds, and that its command for `sh` is one.
const assert = require("node:assert");
const { execFileSync } = require("node:child_process");
const { find, installer } = require("../install");

async function main() {
  const only = (...places) => async (place) => places.includes(place);
  const mine = "/home/me/.klassic/bin/klassic";
  const linux = (setting, works) => find(setting, "linux", "/home/me", works);
  assert.strictEqual(await linux("klassic", only("klassic", mine)), "klassic");
  assert.strictEqual(await linux("", only(mine)), mine);
  assert.strictEqual(await linux("/opt/klassic", only("klassic", mine)), undefined);
  assert.strictEqual(
    await find("klassic", "win32", "C:\\Users\\me", async (place) => place !== "klassic"),
    "C:\\Users\\me\\.klassic\\bin\\klassic.exe",
  );
  const [shell, [option, script]] = installer("linux");
  execFileSync(shell, ["-n", option, script]);
  assert.strictEqual(installer("win32")[0], "powershell");
  console.log("install.js finds the compiler");
}

main().catch((error) => {
  console.error(error);
  process.exitCode = 1;
});
