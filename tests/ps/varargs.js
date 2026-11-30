// Test varargs in function parameters (decl position) and arguments (expr position)
function call(f, ...args) {
  return f(...args);
}

function add(a, b) {
  return a + b;
}

export default call(add, ...[1, 2]);
export const expected = 3;
