// Use complex expressions in the init to make sure tempoararies and jumps
// are correct
const concat = (a = "a" + "", b = "b" + "", c = "c" + "") => a + b + c;

export default {
  one: concat("A"), // Abc
  two: concat("A", "B"), // ABc
  three: concat("A", "B", "C"), // ABC
  // Undefined is replaced, null is not
  undefined_null: concat(null, undefined, "C"), // "nullbC"
  more: concat("A", "B", "C", "D", "E"), // Additional args are tossed
};
export const expected = {
  one: "Abc",
  two: "ABc",
  three: "ABC",
  undefined_null: "nullbC",
  more: "ABC",
};
