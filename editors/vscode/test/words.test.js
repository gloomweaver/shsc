// What VS Code takes for a word: the word pattern of language.json.
const assert = require("assert");
const { test } = require("node:test");
const { wordPattern: p } = require("../language.json");

// As VS Code reads it: a string has no flags.
const pattern = new RegExp(p.pattern ?? p, "g" + (p.flags ?? ""));

test("words", () => {
  const words = (s) => s.match(pattern);
  assert.deepEqual(words("x' = R.initWindow foldl' my_name élan été2"), ["x'", "=", "R", ".", "initWindow", "foldl'", "my_name", "élan", "été2"]);
  assert.deepEqual(words("a >>= b<>c `elem` 42"), ["a", ">>=", "b", "<>", "c", "elem", "42"]);
  assert.deepEqual(words("[x,_y]"), ["x", "_y"]);
});
