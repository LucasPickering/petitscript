# Language Tour

This tour assumes you are already familiar with the basics of JavaScript. You don't need anything more than basics because that's all PS supports.

## Features

These language features from JavaScript are available:

- `const` assignments: `const x = 3;`
- Destructured bindings:
  - Array: `const [a, b] = [1, 2]`
  - Object: `const { c, d } = { c: 3, d: 4 }`
- Literals
  - `null`
  - `undefined`
  - Boolean: `false`/`true`
  - Number: `3.14`, `-17`, `1.01e10`
  - String: `"hello"`/`'world'`
  - Array: `[1, ...[2, 3]]`
  - Object: `{ a: 1, ...{ b: 2, c: 3 } }`
- Templates: `` `hello ${"world"}` ``
- Functions via `function f(...) {...}` _or_ `const f = (...) => {...}`
  - Functions support `...rest` parameters: `function f(...rest) {...}`
  - Calls support spreading: `f(...arr)`
- Unary operators
  - Boolean negation: `!`,
  - Numeric prefixes: `+`/`-`
  - `typeof`
- Binary operators
  - Arithmetic: `+`, `-`, `*`, `/`, `%`
  - Comparison: `===`, `!==`, `<`, `<=`, `>`, `>=`
  - Logical: `&&`, `||`, and `??`
- Conditional ternary operator: `cond ? then : otherwise`
- `if`/`else if`/`else`
- Module exports: `export default ...` or `export const x = ...`
- Module imports
  - Local modules via relative path: `import ... from './common.js'`
  - Native modules via name: `import ... from 'math'`
    - Native modules must be provided by the PS execution runtime
- `async`/`await`
  - TODO note on optionality

Some notable features that are _not_ supported:

- Shitty equality: `==` and `!=`
- `var` and `let`: all bindings are [immutable](#immutability)
- Loops: use [iterators](#iterators) or [recursion](#recursion)
- Classes: good riddance
- `try`/`catch`: all errors are fatal

## Types

TODO

## Immutability

All values and bindings are immutable. `const` is the only way to declare an assignment, and object/array fields can not be assigned to. This makes PetitScript code easy to read and reason about. It forces data to be constructed declaratively, rather than imperatively. For example:

```js
// Illegal! Wrong!!
const o = {};
o.a = 1;
o.b = 2;
// Good!
const o = { a: 1, b: 2 };
```

In addition to making code more linear and declarative, immutability makes the implementation model in Rust much simpler, making embedding and integration easier.

## Iterators

TODO

## Recursion

TODO
