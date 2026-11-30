const o = { a: 1, b: 2, [":::"]: 3 };

export default {
  id: o.a,
  opt: o?.b,
  expr: o[":::"],
  missing: o?.c?.d,
};
export const expected = {
  id: 1,
  opt: 2,
  expr: 3,
  missing: undefined,
};
