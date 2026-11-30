function f(x, y, ...rest) {
  return {
    sum: x + y,
    rest,
  };
}

// Should be { sum: 3, rest: ["a", "b", "c"] }
export default f(1, 2, "a", "b", "c");
