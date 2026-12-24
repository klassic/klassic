// What `tests.js` reads: the tests in a source, and what `klassic test` says.
const assert = require("node:assert");
const { findTests, readResults } = require("../tests");

const source = `import std.test

@test def adds() = assertEqual(1 + 1, 2)

@test
@deprecated("old")
def \u8db3\u3057\u7b97() = {
  // @test def commented() = 1
}
def helper() = "@test def quoted() = 1"
`;
assert.deepStrictEqual(findTests(source), [
  { name: "adds", line: 2, column: 10 },
  { name: "\u8db3\u3057\u7b97", line: 6, column: 4 },
]);

const output = `a.kl
  ok    adds
  FAIL  subtracts
        a.kl:3:1: 1 is not 2
          at a.kl:3:1
  ok    last
2 passed, 1 failed
`;
assert.deepStrictEqual(
  [...readResults(output)],
  [
    ["adds", undefined],
    ["subtracts", "a.kl:3:1: 1 is not 2\n  at a.kl:3:1\n"],
    ["last", undefined],
  ],
);
console.log("tests.js reads tests and their results");
