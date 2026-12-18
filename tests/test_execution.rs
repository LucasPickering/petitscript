use petitscript::{
    Engine, Exports, Source,
    error::{RuntimeError, ValueError},
    value::Number,
};
use pretty_assertions::assert_eq;
use std::{path::Path, sync::LazyLock};
use test_case::test_case;

/// Shared engine used for all tests
static ENGINE: LazyLock<Engine> = LazyLock::new(|| {
    let mut exports = Exports::default();
    exports.export_fn("add", |_, (a, b): (Number, Number)| a + b);
    exports.export_fn("error", |_, ()| -> Result<(), ValueError> {
        Err(ValueError::other("bad thing"))
    });
    Engine::builder()
        .with_stdlib()
        .with_native_module("math", exports)
        .build()
});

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
// TODO enable recursion test case
// #[test_case("recursion.js", [("direct", 0), ("mutual", 0)]; "recursion")]
#[test_case("varargs.js"; "varargs")]
fn execution(file_name: &'static str) {
    let exports = execute(format!("tests/ps/{file_name}"))
        .unwrap_or_else(|error| panic!("{error:#}"));
    let actual = exports.get_default().expect("Expected default export");
    let expected = exports
        .get_named("expected")
        .expect("Expected `expected` export");
    assert_eq!(actual, expected);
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
  ::: tests/ps/common.js:2:28
   |
 2 | export const error = () => x;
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
    let error = execute(format!("tests/ps/error/{file_name}")).unwrap_err();
    let error = if include_trace {
        format!("{error:#}")
    } else {
        format!("{error}")
    };
    assert_eq!(error, expected_error);
}

/// Compile and execute a program
///
/// If the program succeeds, expected no named exports and return the default
/// export.
fn execute(path: impl AsRef<Path>) -> Result<Exports, RuntimeError> {
    let path = path.as_ref();
    // Sanity check
    assert!(path.exists(), "Path {} does not exist", path.display());
    // Only propagate runtime errors. Everything else is a panic.
    let source = Source::file(path).unwrap();
    let program = source.parse().unwrap();
    let world = ENGINE.instantiate(program);
    world.run()
}
