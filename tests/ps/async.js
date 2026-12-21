export async function f() {
  return await Promise.resolve(123);
}

// Promises use reference equality, so passing the exact same promise should
// match
const promise = f();
export default { promise, resolved: await f() };
export const expected = { promise, resolved: 123 };
