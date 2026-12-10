use petitscript::{
    Engine, Exports, Source, World, error::RuntimeError, value::Number,
};
use pretty_assertions::assert_eq;
use std::{path::Path, sync::LazyLock};
use test_case::test_case;

fn add(_: &World, (a, b): (Number, Number)) -> Number {
    a + b
}

/// Shared engine used for all tests
static ENGINE: LazyLock<Engine> = LazyLock::new(|| {
    let mut exports = Exports::default();
    exports.export_fn("add", add);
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
    let actual = exports.default.as_ref().expect("Expected default export");
    let expected = exports
        .named
        .get("expected")
        .expect("Expected `expected` export");
    assert_eq!(actual, expected);
}

/// Test error cases during execution
///
/// Assert the program fails with the given error message.
#[test_case(
    "importUnknown.js",
    "Module does not provide an export with the name `unknown`";
    "import_unknown"
)]
fn error(file_name: &'static str, expected_error: &'static str) {
    let error = execute(format!("tests/ps/{file_name}")).unwrap_err();
    let error = format!("{error:#}");
    assert!(
        error.contains(expected_error),
        "Expected error message to contain `{expected_error}`\nbut it was:\n\
        {error}"
    );
}

/// Test stack traces on runtime errors
///
/// This format is pretty specific and feels odd to test, but I want to make
/// sure SOMETHING is testing stack traces.
#[test]
fn error_stack_trace() {
    let error = execute("tests/ps/stackTrace.js").unwrap_err();
    let error = format!("{error:#}");
    assert_eq!(
        error,
        "
error: `x` is not defined
   |
   = note: most recent call last
  --> tests/ps/stackTrace.js:11:16
   |
11 | export default g();
   |                ^^^ in <module>
   |
  ::: tests/ps/stackTrace.js:8:10
   |
 8 |   return f() + 1;
   |          ^^^ in g
   |
  ::: tests/ps/stackTrace.js:4:10
   |
 4 |   return error();
   |          ^^^^^^^ in f
   |
  ::: tests/ps/common.js:2:28
   |
 2 | export const error = () => x;
   |                            ^ in error
",
    );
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
