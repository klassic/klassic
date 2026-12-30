import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";
const bytes = await readFile(process.argv[2]);
assert.ok(WebAssembly.validate(bytes), "invalid WebAssembly");
const module = await WebAssembly.compile(bytes);
for (const name of ["name", "klassic.locations"]) {
  assert.equal(WebAssembly.Module.customSections(module, name).length, 1);
}
const instance = await WebAssembly.instantiate(module, {
  klassic: {
    random(p, n) {
      try {
        const data = new Uint8Array(instance.exports.memory.buffer, p, n);
        for (let i = 0; i < n; i += 65536) crypto.getRandomValues(data.subarray(i, i + 65536));
        return 0;
      } catch {
        return 1;
      }
    },
    zoneOffset(ms) {return BigInt(-new Date(Number(ms)).getTimezoneOffset() * 60000)},
    sleep(ms) {
      if (ms > 0n) Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, Number(ms));
    },
    writeError(p, n) {
      process.stderr.write(Buffer.from(new Uint8Array(instance.exports.memory.buffer, p, n)));
    },
    nanos() {return process.hrtime.bigint()},
    clock() {return BigInt(Date.now())},
    terminate(code) {process.exit(code)},
    environment(key) {
      const view = new DataView(instance.exports.memory.buffer);
      const p = Number(key & 0xffffffffn);
      const name = new TextDecoder().decode(new Uint8Array(view.buffer, p + 4, view.getUint32(p, true)));
      if (name !== "PATH" || process.env.PATH == null) return 4n << 32n;
      const bytes = new TextEncoder().encode(process.env.PATH);
      const address = instance.exports.allocate(4 + bytes.length);
      const memory = instance.exports.memory.buffer;
      new DataView(memory).setUint32(address, bytes.length, true);
      new Uint8Array(memory, address + 4, bytes.length).set(bytes);
      return (2n << 32n) | BigInt(address);
    },
    arguments() {
      const values = process.argv.slice(3);
      const api = instance.exports;
      const base = api.allocate(8 + 8 * values.length);
      new DataView(api.memory.buffer).setUint32(base + 4, values.length, true);
      for (const [i, value] of values.entries()) {
        const bytes = new TextEncoder().encode(value);
        const address = api.allocate(4 + bytes.length);
        const view = new DataView(api.memory.buffer);
        view.setUint32(address, bytes.length, true);
        new Uint8Array(api.memory.buffer, address + 4, bytes.length).set(bytes);
        view.setBigUint64(base + 8 + i * 8, (2n << 32n) | BigInt(address), true);
      }
      return (6n << 32n) | BigInt(base);
    },
    write(p, n) {
      const data = new Uint8Array(instance.exports.memory.buffer, p, n);
      process.stdout.write(Buffer.from(data));
    }
  }
});
const initialBytes = instance.exports.memory.buffer.byteLength;
instance.exports._start();
if (process.argv.includes("--check-gc")) {
  assert.ok(instance.exports.collections.value > 1, "no repeated collections");
  assert.ok(instance.exports.memory.buffer.byteLength - initialBytes < 1024 * 1024,
            "live heap should be bounded");
}
