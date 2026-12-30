// Force an early wake without depending on host timer resolution.
import { WASI } from "node:wasi";
import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";

const wasi = new WASI({ version: "preview1" });
const imports = wasi.getImportObject();
const requests = [];
let now = 0n;
imports.wasi_snapshot_preview1.clock_time_get = (id, precision, out) => {
  assert.equal(id, 1);
  new DataView(instance.exports.memory.buffer).setBigUint64(out, now, true);
  return 0;
};
imports.wasi_snapshot_preview1.poll_oneoff = (input, output, count, events) => {
  assert.equal(count, 1);
  const view = new DataView(instance.exports.memory.buffer);
  const requested = view.getBigUint64(input + 24, true);
  requests.push(requested);
  assert.ok(requests.length <= 2);
  now += requests.length === 1 ? 1000000n : requested;
  view.setUint16(output + 8, 0, true);
  view.setUint32(events, 1, true);
  return 0;
};
const { instance } = await WebAssembly.instantiate(await readFile(process.argv[2]), imports);
assert.equal(wasi.start(instance), 0);
assert.deepEqual(requests, [3000000n, 2000000n]);
