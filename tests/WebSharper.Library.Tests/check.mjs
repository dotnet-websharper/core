// Loads the npm-facing output, run after the build of the project.
import assert from "node:assert/strict";
import * as lib from "./build/index.js";

assert.equal(lib.Add(1, 2), 3);
assert.equal(lib.DictAddAndLookup("x"), 1);
assert.equal(lib.version(), "1.0.0");
assert.equal(lib.addEleven(1), 12);
console.log("npm-facing output ok");
