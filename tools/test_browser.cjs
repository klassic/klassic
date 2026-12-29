// Run with Playwright installed in NODE_PATH.
const {chromium, firefox, webkit} = require("playwright");
const fs = require("node:fs");
const http = require("node:http");
const os = require("node:os");
const {join} = require("node:path");
const {spawn, spawnSync} = require("node:child_process");
const {once} = require("node:events");
const assert = require("node:assert/strict");

async function test(program) {
  const path = program === "browser" ? "tests/wasm/browser.kl" : "examples/everywhere/" + program + ".kl";
  const server = spawn(process.argv[2], ["serve", path]);
  try {
    const [message] = await Promise.race([
      once(server.stderr, "data"),
      once(server, "exit").then(([status]) => {throw Error("Server exited " + status)}),
    ]);
    assert.match(message.toString(), /Serving http/);
    const url = "http://127.0.0.1:8080/";
    assert.equal((await fetch(url + "Cargo.toml")).status, 404);
    await exercise(program, url);
  } finally {if (server.exitCode === null) {server.kill(); await once(server, "exit");}}
}

async function exercise(program, url) {
  for (const engine of [chromium, firefox, webkit]) {
    const chrome = engine === chromium && process.env.KLASSIC_CHROME === "1";
    const browser = await engine.launch(chrome ? {channel:"chrome"} : {});
    try {
      const page = await browser.newPage();
      const errors = [];
      page.on("pageerror", e => errors.push(e.message));
      await page.goto(url);
      if (program === "browser") {
        await page.getByText("async ok", {exact:true}).waitFor({timeout:5000});
        await page.getByText(/^async [0-9]+$/).waitFor({timeout:5000});
        await page.getByText("404 handled").waitFor({timeout:5000});
      } else if (program === "widgets") {
        await page.locator("input").fill("水を飲む");
        await page.getByText("Add note").click();
        assert.equal(await page.locator("input").inputValue(), "");
        assert.equal(await page.locator("p").textContent(), "水を飲む / ");
        await page.getByText("Clear").click();
        assert.equal(await page.locator("p").textContent(), "");
      } else {
        await page.getByText("Daily goal: 0%", {exact:true}).waitFor({timeout:5000});
        for (let i=0; i<4; i++) await page.getByText("Add a glass").click();
        assert.equal(await page.locator("p").last().textContent(), "Daily goal: 50%");
        const pixels = await page.locator("canvas").evaluate(c => {
          const ctx = c.getContext("2d");
          return [10,310].map(x=>Array.from(ctx.getImageData(x,10,1,1).data));
        });
        assert.notDeepEqual(pixels[0], pixels[1]);
        await page.reload();
        await page.getByText("Daily goal: 50%", {exact:true}).waitFor({timeout:5000});
        await page.getByText("Reset").click();
        assert.equal(await page.locator("p").last().textContent(), "Daily goal: 0%");
      }
      assert.deepEqual(errors, []);
      console.log(program, chrome ? "Chrome" : engine.name(), browser.version(), "OK");
    } finally {await browser.close()}
  }
}

// Host only the three published files under a non-root URL. The build
// should be portable to an ordinary static host without klassic serve.
async function published() {
  const root = fs.mkdtempSync(join(os.tmpdir(), "klassic-web-"));
  const types = new Map([
    ["tracker.html", "text/html; charset=utf-8"],
    ["tracker.js", "text/javascript"],
    ["tracker.wasm", "application/wasm"],
  ]);
  const server = http.createServer((request, response) => {
    for (const [name, mime] of types) {
      if (request.url === "/release/" + name) {
        response.writeHead(200, {"Content-Type": mime});
        response.end(fs.readFileSync(join(root, name)));
        return;
      }
    }
    response.writeHead(404).end();
  });
  try {
    const build = () => spawnSync(process.argv[2], [
      "build", "--target", "web", "examples/everywhere/main.kl",
      "-o", join(root, "tracker.wasm")
    ], {encoding: "utf8"});
    const js = join(root, "tracker.js");
    fs.writeFileSync(js, "// custom script");
    const refused = build();
    assert.match(refused.stderr, /refusing to replace/);
    assert.notEqual(refused.status, 0);
    assert.equal(fs.readFileSync(js, "utf8"), "// custom script");
    assert.deepEqual(fs.readdirSync(root), ["tracker.js"]);
    fs.unlinkSync(js);
    for (let i = 0; i < 2; i++) {
      const result = build();
      assert.equal(result.status, 0, result.stderr);
      assert.deepEqual(fs.readdirSync(root).sort(), [...types.keys()]);
    }
    assert.ok(WebAssembly.validate(fs.readFileSync(join(root, "tracker.wasm"))));
    server.listen(0, "127.0.0.1");
    await once(server, "listening");
    await exercise("published", "http://127.0.0.1:" + server.address().port + "/release/tracker.html");
  } finally {
    if (server.listening) await new Promise(resolve => server.close(resolve));
    fs.rmSync(root, {recursive: true, force: true});
  }
}

async function main() {
  for (const program of ["main", "widgets", "browser"]) await test(program);
  await published();
}
main().catch(error => {console.error(error); process.exitCode = 1;});
