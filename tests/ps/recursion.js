// Direct and mutual recursion

const f = (n) => {
  if (n <= 0) {
    return 0;
  }
  return f(n - 1) + 1;
};

const g1 = (n) => {
  if (n <= 0) {
    return 0;
  }
  return g2(n) + 1;
};
const g2 = (n) => {
  return g1(n - 1);
};

export default { direct: f(10), mutual: g1(10) };
export const expected = { direct: 10, mutual: 10 };
