const o = {
  a: 1,
  b: 2,
  friends: ["ken", 42.0, false],
};

const s = JSON.stringify(o);
const parsed = JSON.parse(s);

export default parsed;
export const expected = o;
