import { WASI } from "node:wasi";
import { readFile } from "node:fs/promises";

const file = process.argv[2];
const bytes = await readFile(file);
if (!WebAssembly.validate(bytes)) throw new Error("Invalid WebAssembly module");
const wasi = new WASI({version: "preview1", args: process.argv.slice(2), env: {PATH: process.env.PATH ?? ""}});
const {instance} = await WebAssembly.instantiate(bytes, wasi.getImportObject());
process.exitCode = wasi.start(instance);
