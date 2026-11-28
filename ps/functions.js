function f(x, y, ...rest) {
  return {
    sum: x + y,
    array: ["start", ...rest],
  };
}

// Should be { sum: 3, array: ["start", "a", "b", "c"] }
export default f(1, 2, ["a", "b", "c"]);
