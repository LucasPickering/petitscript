// import { add as addNative } from "math";
import { add as addLocal } from "./common.js";
const addNative = addLocal;

const x = 2; // This gets shadowed by the forward capture

const f = () => {
  const y = 3;
  const z = 10; // Should *not* get captured
  // Imports should be captured too
  const g = (z) => addLocal(addNative(x, y), z);
  const x = 7; // Forward capturing *is* allowed
  return g;
};

const g = f();
export default g(4);
export const expected = 9; // 7 + 3 + 4 = 14
