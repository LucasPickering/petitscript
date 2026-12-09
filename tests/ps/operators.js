// Test every unary/binary/ternary operator

export default {
  // unary
  not: !false,
  plus: +3.14,
  minus: -3.14,
  typeof: typeof "s",

  // math
  add: 32 + 8,
  sub: 32 - 8,
  mul: 32 * 8,
  div: 32 / 8,
  mod: 32 % 8,
  // comparison
  equal: 3 === 3,
  not_equal: 3 !== 3,
  less_than_false: 3 < 3,
  less_than_true: 2 < 3,
  less_than_equal_false: 4 <= 3,
  less_than_equal_true: 3 <= 3,
  greater_than_false: 3 > 3,
  greater_than_true: 4 > 3,
  greater_than_equal_false: 2 >= 3,
  greater_than_equal_true: 3 >= 3,
  // logical - should short circuit
  and_left: false && null.x,
  and_right: true && 3,
  or_left: true || null.x,
  or_right: false || 3,
  nullish_left: 3 ?? null.x,
  nullish_right: null ?? 3,

  // ternary
  ternary_false: false ? null.x : 3,
  ternary_true: true ? 3 : null.x,
};
export const expected = {
  not: true,
  plus: 3.14,
  minus: 0 - 3.14, // Don't reuse the minus op
  typeof: "string",
  add: 40,
  sub: 24,
  mul: 256,
  div: 4,
  mod: 0,
  equal: true,
  not_equal: false,
  less_than_false: false,
  less_than_true: true,
  less_than_equal_false: false,
  less_than_equal_true: true,
  greater_than_false: false,
  greater_than_true: true,
  greater_than_equal_false: false,
  greater_than_equal_true: true,
  and_left: false,
  and_right: 3,
  or_left: true,
  or_right: 3,
  nullish_left: 3,
  nullish_right: 3,
  ternary_false: 3,
  ternary_true: 3,
};
