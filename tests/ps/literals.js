// String, array, and object literals

const string = "backslash: \\ newline: \n tab: \t ignored newline: \
same line!";
const a = 1;
const array = [a, 2, ...[3, 4, 5]];
const object = {
  a,
  b: 2,
  ...{ c: 3, d: 4 },
  e: 5,
};

export default { string, array, object };
export const expected = {
  string: "backslash: \\ newline: \n tab: \t ignored newline: same line!",
  array: [1, 2, 3, 4, 5],
  object: { a: 1, b: 2, c: 3, d: 4, e: 5 },
};
