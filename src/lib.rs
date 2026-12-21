#![forbid(unsafe_code)]
#![deny(clippy::all)]
// Enable automatic feature tagging in docs
#![cfg_attr(docsrs, feature(doc_cfg))]

//! PetitScript is a **minimal** JavaScript subset designed for embeddability
//!
//! PetitScript is intended as sidecar language for extensible scripting
//! attached to Rust programs. It serves a related role to [Lua](https://www.lua.org/),
//! [Rhai](https://docs.rs/rhai/latest/rhai/), and others. **However**,
//! PetitScript is more specifically designed for app configuration. The
//! [immutable semantics](#immutability) are meant to force declarative code
//! that is easy to read and reason about.
//!
//! The primary advantage of PS over other scripting languages is the
//! familiarity of its syntax and semantics. Most people already know
//! JavaScript, and PS avoids the complex features and footguns that JS novice's
//! may not know. This similarity to JS not only makes it easy to learn, it
//! also makes JS tooling applicable. You can use both JavaScript and TypeScript
//! language servers and formatters to write PetitScript.
//!
//! Some neat features of PetitScript:
//! - Easily [define native functions](#native-modules) callable from PS code
//! - Build and inspect programs via the minimal [abstract syntax tree](ast)
//! - Freely [clone and share PS values across threads](#multithreading)
//! - [Serde integration](crate::serde)
//!
//! Some language features that PetitScript supports:
//! - Primitive types
//! - Arrays and objects
//! - Local and native modules
//!
//! Here's an **incomplete** list of JavaScript features that are *not*
//! supported by PetitScript:
//! - Mutability
//! - Loops
//! - Classes
//! - Prototypes
//! - Object methods
//! - Try/catch
//! - Async
//!
//! # Immutability
//!
//! All values and bindings are immutable. `const` is the only way to declare
//! an assignment, and object/array fields can not be assigned to. This makes
//! PetitScript code easy to read and reason about. It forces data to be
//! constructed declaratively, rather than imperatively. For example:
//!
//! ```js
//! // Illegal! Wrong!!
//! const o = {};
//! o.a = 1;
//! o.b = 2;
//! // Good!
//! const o = {a: 1, b: 2};
//! ```
//!
//! Without mutability, loops have minimal value. Therefore, they don't exist in
//! PetitScript. Instead, using [iterator methods](TODO) and
//! [recursion](#recursion). In addition, immutability makes the memory model in
//! Rust must simpler. Every non-primitive value is reference-counted via
//! [`Arc`], allowing it to be cheaply cloned and shared, even [across
//! threads](#multithreading).
//!
//! # Usage
//!
//! PetitScript has a few core types that
//!
//! - [`Source`]: A source code provider (e.g. a file or in-memory string)
//! - [`Program`]: A parsed and compiled program
//! - [`Environment`]: A definition of what names and data are available to
//!   programs at runtime
//! - [`World`]: A program bound to an engine; the world enables execution
//! - [`Exports`]: A collection of values exported by a module
//! - [`Value`]: A PetitScript runtime value (string, array, etc.)
//!
//! # Examples
//!
//! The simplest example of parsing and executing some PetitScript code:
//!
//! ```
//! use petitscript::{Environment, Program, World};
//! let code = "export default 4;";
//! let exports = petitscript::run(code).unwrap();
//! assert_eq!(exports.get_default(), Some(&4.into()));
//! // This is equivalent to:
//! let program = Program::parse(code).unwrap(); // Parsing is fallible
//! let world = World::new(program);
//! let exports2 = world.run().unwrap(); // Execution is fallible
//! assert_eq!(exports, exports2);
//! ```
//!
//! > **To load from a file, use [`Source::file`].**
//!
//! The more verbose version is useful when you want customize or reuse your
//! [`World`].
//!
//! ## Native Modules
//!
//! Native modules allow you to expose Rust functions to PetitScript code. You
//! can do this by customizing the [`Environment`] that your [`World`] is
//! constructed with.
//!
//! PetitScript's standard library has no random library, so here's an example
//! of a random number generator:
//!
//! ```
//! # use petitscript::{Environment, Exports, Program, World};
//! let mut module = Exports::default();
//! // Native functions always take two parameters: the executing World and
//! // the args passed from the PS call. The PS args will be packed into a
//! // tuple.
//! module.export_fn("random", |_, ()| {
//!     // chosen by fair dice roll
//!     // guaranteed to be random
//!     4
//! });
//! // Fork from the stdlib environment so we still get the standard library
//! // If you JUST want your native module available, use Environment::builder()
//! let env = Environment::stdlib()
//!     .fork()
//!     .module("random", module)
//!     .build();
//!
//! let program = Program::parse(
//!     "import { random } from 'random'; export default random();",
//! )
//! .unwrap();
//! let exports = World::with_env(env, program).run().unwrap();
//! assert_eq!(exports.into_default(), Some(4.into()));
//! ```
//!
//! See [`Exports::export_fn`] for examples of arguments, return types, and
//! errors.
//!
//!
//! ## Local Modules
//!
//! PetitScript modules can import other modules on the local file system.
//! These are called *local modules*.
//!
//! ```js
//! // main.js
//! import { add } from './math.js';
//!
//! export default add(1, 2);
//! ```
//!
//! ```js
//! // math.js
//! export const add = (a, b) => a + b;
//! ```
//!
//! Import paths must use the *entire file name* (extension cannot be omitted).
//!
//! ## App Data
//!
//! App data is arbitrary data stored in an [`Environment`]. The app data is
//! exposed to each native function call via [`World`]. This provides a conduit
//! between native functions and external program context. For example, you can
//! use it to pass a database connection from native PS functions.
//!
//! **App data is keyed by its type**, meaning you can only register one app
//! data value for any specific type `T`.
//!
//! ```
//! # use petitscript::{Environment, Exports, Program, World};
//! # use std::sync::atomic::{AtomicU32, Ordering};
//! struct Counter(AtomicU32);
//!
//! // Define your native module
//! let mut module = Exports::default();
//! module.export_fn("counter", |world, ()| {
//!     // App data is immutable, so we have to use an atomic primitive
//!     let counter = world.app_data::<Counter>().unwrap();
//!     counter.0.fetch_add(1, Ordering::Relaxed)
//! });
//!
//! let env = Environment::stdlib()
//!     .fork()
//!     // Attach app data and it will be available to counter()
//!     .app_data(Counter(0.into()))
//!     .module("counter", module)
//!     .build();
//!
//! let program = Program::parse(
//!     "import { counter } from 'counter';
//!     export default [counter(), counter(), counter()];",
//! )
//! .unwrap();
//! let mut world = World::with_env(env, program);
//!
//! let exports = world.run().unwrap();
//! assert_eq!(exports.into_default(), Some([0, 1, 2].into()));
//! ```
//!
//! ## Calling Functions
//!
//! Functions exported from an invocation can then be called later:
//!
//! ```
//! # use petitscript::{Environment, Program, Value, World};
//! // Export a function
//! let program = Program::parse("export const f  = (n) => n * 2;").unwrap();
//! let world = World::new(program);
//! let exports = world.run().unwrap();
//! // Grab the exported function
//! let [value] = exports.into_named(["f"]);
//! let f = value.try_into_function().unwrap();
//! assert_eq!(f.to_string(), "[Function `f` (user)]");
//! // The function MUST be invoked in the world that produced it
//! assert_eq!(world.call(f, [4]).unwrap(), 8.into());
//! ```
//!
//! ## Recursion
//!
//! TODO
//!
//! ## Multithreading
//!
//! Everycore type in PetitScript is immutable and [reference-counted](Arc),
//! meaning it can be cheaply cloned and shared.
//!
//! ```
//! # use petitscript::{Environment, Program, Value, World, value::ValueType};
//! let program = Program::parse("export const f  = (n) => n * 2;").unwrap();
//! let world = World::new(program);
//!
//! // Worlds can be cloned and shared across threads
//! let w = world.clone();
//! let [value] = std::thread::spawn(move || {
//!     // Values, including functions, can be passed across thread boundaries
//!     let exports = w.run().unwrap();
//!     exports.into_named(["f"])
//! })
//! .join()
//! .unwrap();
//! let f = value.try_into_function().unwrap();
//! assert_eq!(f.to_string(), "[Function `f` (user)]");
//! // You can even call the function in a new thread!
//! assert_eq!(world.call(f, [2]).unwrap(), 4.into());
//! ```
//!
//! <div class="warning">
//!
//! The PetitScript standard library does *not* provide any multithreading
//! within PetitScript code. However, the simple memory model means you can
//! easily provide that via your own native module!
//!
//! </div>
//!
//! # Feature Flags
//!
//! - `buffer`: Enable [binary buffers](Value::Buffer) via the [`bytes`] crate
//! - `report`: Enable pretty [error reporting](error::Report)
//! - `serde`: Enable [`serde`] support

mod asm;
pub mod ast;
mod environment;
pub mod error;
mod name;
#[cfg(feature = "serde")]
pub mod serde;
mod source;
mod stdlib;
#[cfg(test)]
mod test_util;
mod util;
pub mod value;
mod vm;
mod world;

pub use crate::{error::Error, value::Value};
// A bug in rustdoc shows re-exports from private modules if they're grouped
// with re-exports from public modules. Separate these out so they're ONLY
// inlined.
pub use crate::{
    asm::Program,
    environment::{Environment, EnvironmentBuilder},
    name::NativeModuleName,
    source::Source,
    world::{Exports, World},
};

/// Debug-only exports
#[cfg(feature = "unstable-debug")]
#[doc(hidden)]
pub mod debug {
    pub use crate::{
        asm::{InstructionPointer, NamedValue},
        source::SourceId,
        vm::VirtualMachine,
    };
}

/// Execute a program and return its exports
///
/// This is the simplest way to run PetitScript code. It doesn't allow any
/// environment customization. Subsequent executions will have to re-parse
/// and re-compile the source code.
pub fn run(source: impl Into<Source>) -> Result<Exports, Error> {
    let program = Program::parse(source.into())?;
    let world = World::new(program);
    let exports = world.run()?;
    Ok(exports)
}
