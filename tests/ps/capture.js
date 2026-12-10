import { add as addNative } from "math";
import { add as addLocal } from "./common.js";

const x = 2;

const f = () => {
  const y = 3;
  const z = 10; // Should *not* get captured
  // Imports should be captured too
  const g = (z) => addLocal(addNative(x, y), z);
  const x = 10; // Should *not* get captured
  return g;
};

const g = f();
export default g(4);
export const expected = 9; // 2 + 3 + 4 = 9
