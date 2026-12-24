//! Test successful execution and runtime errors

use petitscript::{
    Environment, ModuleBuilder, Source, Value, World, error::ValueError,
    value::Number,
};
use pretty_assertions::assert_eq;
use std::{cell::LazyCell, path::Path};
use test_case::test_case;

thread_local! {
    /// Shared environment used for all tests
    ///
    /// Use a thread local because it's !Send without the `send` crate feature.
    static ENV: LazyCell<Environment> = LazyCell::new(|| {
        let math = ModuleBuilder::new()
            .value("one", 1)
            .function("add", |_, (a, b): (Number, Number)| a + b)
            .function("error", |_, ()| -> Result<(), ValueError> {
                Err(ValueError::other("bad thing"))
            });
        Environment::stdlib().fork().module("math", math).build()
    });
}

/// Test a full compile+execution pipeline for an external PS file
///
/// This expects the script to both compile and execute successfully, and
/// compares the `default` export to the export named `expected`. Storing the
/// expectation in the script makes the test cases easier to read.
#[test_case("bindings.js"; "bindings")]
#[test_case("capture.js"; "capture")]
#[test_case("importLocal.js"; "import_local")]
#[test_case("importNative.js"; "import_native")]
#[test_case("json.js"; "json")]
#[test_case("literals.js"; "literals")]
#[test_case("operators.js"; "operators")]
#[test_case("parameterInit.js"; "parameter_init")]
#[test_case("parameterScope.js"; "parameter_scope")]
#[test_case("propertyAccess.js"; "property_access")]
#[test_case("prototype.js"; "prototype")]
#[test_case("template.js"; "template")]
// #[test_case("recursion.js", [("direct", 0), ("mutual", 0)]; "recursion")]
#[test_case("varargs.js"; "varargs")]
fn execution(file_name: &'static str) {
    let exports = make_world(format!("tests/ps/{file_name}"))
        .run()
        .unwrap_or_else(|error| panic!("{error:#}"));
    let actual = exports.get_default().expect("Expected default export");
    let expected = exports
        .get_named("expected")
        .expect("Expected `expected` export");
    assert_eq!(actual, expected);
}

/// Test a full compile+execution pipeline with async enabled
#[tokio::test]
async fn execution_async() {
    let world = make_world("tests/ps/async.js");
    let exports = world
        .run_async()
        .await
        .unwrap_or_else(|error| panic!("{error:#}"));
    let actual = exports.get_default().expect("Expected default export");
    let expected = exports
        .get_named("expected")
        .expect("Expected `expected` export");
    assert_eq!(actual, expected);

    // Call the function directly and it should resolve the promise
    let [function] = exports.into_named(["f"]);
    let function = function.try_into_function().unwrap();
    assert_eq!(
        world.call_async(function, [] as [Value; 0]).await.unwrap(),
        123.into()
    );
}

/// Test error cases during execution
///
/// Assert the program fails with the given error message.
#[test_case(
    "importUnknown.js",
    "module does not provide an export with the name `unknown`",
    false; "import_unknown"
)]
#[test_case(
    "stackTrace.js",
    // This format is pretty specific and feels odd to test, but I want to make
    // sure SOMETHING is testing stack traces.
    "
error: `x` is not defined
   |
   = note: most recent call last
  --> tests/ps/error/stackTrace.js:11:16
   |
11 | export default g();
   |                ^^^ in <module>
   |
  ::: tests/ps/error/stackTrace.js:8:10
   |
 8 |   return f() + 1;
   |          ^^^ in g
   |
  ::: tests/ps/error/stackTrace.js:4:10
   |
 4 |   return error();
   |          ^^^^^^^ in f
   |
  ::: tests/ps/common.js:7:28
   |
 7 | export const error = () => x;
   |                            ^ in error
",
    true; "stack_trace"
)]
#[test_case(
    // Error converting an argument to a native fn
    "nativeArgument.js",
    "in `add`: argument 1: type error: expected number, received string",
    false; "native_argument"
)]
#[test_case(
    // Error IN a native fn
    "nativeError.js", "in `error`: bad thing", false; "native_error"
)]
fn error(
    file_name: &'static str,
    expected_error: &'static str,
    include_trace: bool,
) {
    let error = make_world(format!("tests/ps/error/{file_name}"))
        .run()
        .unwrap_err();
    let error = if include_trace {
        format!("{error:#}")
    } else {
        format!("{error}")
    };
    assert_eq!(error, expected_error);
}

/// Compile a program and build a World for it
fn make_world(path: impl AsRef<Path>) -> World {
    let path = path.as_ref();
    // Sanity check
    assert!(path.exists(), "Path {} does not exist", path.display());
    // Only propagate runtime errors. Everything else is a panic.
    let source = Source::file(path).unwrap();
    let program = source.parse().unwrap();
    World::with_env(ENV.with(|env| (*env).clone()), program)
}
