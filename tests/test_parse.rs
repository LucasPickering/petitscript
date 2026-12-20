//! Test parser and compile errors

use petitscript::{Program, Source, error::ParseErrors};
use pretty_assertions::assert_eq;
use std::path::Path;
use test_case::test_case;

/// Test parse/compile error cases
///
/// Each case should emit exactly one error.
#[test_case(
    "importCycle1.js",
    // It identifies importCycle1.js as the first cyclic link even though its
    // two imports used different forms
    "cyclic import: tests/ps/error/importCycle1.js has already been imported";
    "import_cycle"
)]
fn error(file_name: &'static str, expected_error: &'static str) {
    let errors = parse(format!("tests/ps/error/{file_name}")).unwrap_err();
    let [error] = errors.errors.as_slice() else {
        panic!("Expected exactly 1 error: {errors:#}")
    };
    assert_eq!(error.to_string(), expected_error);
}

/// Parse and compile a program
fn parse(path: impl AsRef<Path>) -> Result<Program, ParseErrors> {
    let path = path.as_ref();
    // Sanity check
    assert!(path.exists(), "Path {} does not exist", path.display());
    // Only propagate runtime errors. Everything else is a panic.
    let source = Source::file(path).unwrap();
    Program::parse(source)
}
