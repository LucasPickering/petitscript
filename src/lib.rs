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
//! [immutable semantics](https://petitscript.lucaspickering.me/language_tour.html#immutability)
//! force declarative code that is easy to read and reason about.
//!
//! The primary advantage of PS over other scripting languages is the
//! familiarity of its syntax and semantics. Most people already know
//! JavaScript, and PS avoids the complex features and footguns that JS novice's
//! may not know. This similarity to JS not only makes it easy to learn, it
//! also makes JS tooling applicable. You can use both JavaScript and TypeScript
//! language servers and formatters to write PetitScript.
//!
//! # Language
//!
//! For a guide to the PetitScript language, see the [language tour](https://petitscript.lucaspickering.me/language_tour.html).
//!
//! # Features
//!
//! ## Native Modules
//!
//! Native modules expose Rust code to PetitScript. See
//! [`EnvironmentBuilder::module`] to declare a native module.
//!
//! ## Abstract Syntax Tree
//!
//! You can build PetitScript programs directly (i.e. without source code) via
//! the minimal abstract syntax tree. ASTs can be inspected and
//! stringified back to source code. See the [`ast`] module.
//!
//! ## Serde
//!
//! Serde support is enabled via the `serde` feature flag. See the [`serde`]
//! module.
//!
//! ## Async/Await
//!
//! PetitScript's async support is implemented through Rust's own `async`. This
//! means it's runtime-agnostic. The `await` keyword in PetitScript code
//! bubbles up to an `await` in Rust. To avoid `async`/`await` overhead for
//! sync code, `async` has a separate set of methods:
//!
//! - Declare native async functions with
//!   [`export_fn_async`](Exports::export_fn_async)
//! - Execute async code with [`World::run_async`] and [`World::call_async`]
//!
//! If an `await` is encountered while *not* using the `_async` functions, it
//! will produce a [runtime error](error::RuntimeErrorKind::IllegalAwait).
//!
//! ## `Send`/`Sync`
//!
//! By default, PetitScript types are **not** thread-safe. Enable the `send`
//! feature flag to have all types implement [`Send`] and [`Sync`]. This enables
//! sharing across Rust threads. See the [multithreading
//! example](#multithreading).
//!
//! # Examples
//!
//! The API has a few core types:
//!
//! - [`Source`]: A source code provider (e.g. a file or in-memory string)
//! - [`Program`]: A parsed and compiled program
//! - [`Environment`]: A definition of what names and data are available to
//!   programs at runtime
//! - [`World`]: A program bound to an environment; the world enables execution
//! - [`Exports`]: A collection of values exported by a module
//! - [`Value`]: A PetitScript runtime value (string, array, etc.)
//!
//! The simplest example of parsing and executing some PetitScript code:
//!
//! ```
//! let exports = petitscript::run("export default 4;").unwrap();
//! assert_eq!(exports.into_default(), Some(4.into()));
//! ```
//!
//! And a slightly more verbose version:
//!
//! ```
//! use petitscript::{Environment, Program, Source, World};
//! let source = Source::raw("export default 4;"); // Load code
//! let program = Program::parse(source).unwrap();
//! let env = Environment::stdlib();
//! let world = World::with_env(env.into(), program);
//! let exports = world.run().unwrap(); // Execution is fallible
//! assert_eq!(exports.into_default(), Some(4.into()));
//! ```
//!
//! The more verbose version exposes the points where you can customize the
//! process:
//! - [Load source code from a file](Source::file)
//! - [Inspect the parsed program](ast)
//! - [Customize the environment with native
//!   modules](EnvironmentBuilder::module)
//! - [Reuse the `World` for subsequent function calls](#calling-functions)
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
//! # use petitscript::{Environment, ModuleBuilder, Program, World};
//! # use std::sync::atomic::{AtomicU32, Ordering};
//! #[derive(Debug)]
//! struct Counter(AtomicU32);
//!
//! // Define your native module
//! let module = ModuleBuilder::new().function("counter", |world, ()| {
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
//! ## Multithreading
//!
//! > **Requires the `send` crate feature enabled**
//!
//! **With the `send` feature**, every core type in PetitScript is
//! immutable and [reference-counted](std::sync::Arc), meaning it can be cheaply
//! cloned and shared.
//!
//! ```
//! # #[cfg(feature = "send")]
//! # {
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
//! # }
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
//! - `send`: Enable `Send + Sync` for all PS types
//!   - This makes `World`, `Value`, etc. thread-safe, but imposes the same
//!     requirements on app data, so it's disabled by default.
//!   - See the [multithreading example](#multithreading).
//! - `serde`: Enable [`serde`] support

mod asm;
pub mod ast;
mod environment;
pub mod error;
mod module;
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
    module::{Exports, ModuleBuilder},
    name::NativeModuleName,
    source::Source,
    world::World,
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
