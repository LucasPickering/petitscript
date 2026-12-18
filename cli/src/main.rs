use annotate_snippets::Renderer;
use clap::Parser;
use petitscript::{
    Engine, Exports, Program, Source, error::Error, value::Number,
};
use std::{
    error::Error as StdError,
    ffi::OsStr,
    fs::{self, File},
    io::{self, Write},
    path::{Path, PathBuf},
    process::ExitCode,
    sync::LazyLock,
};

/// File extension for PetitScript assembly
const ASSEMBLY_EXTENSION: &str = "psm";
static ENGINE: LazyLock<Engine> = LazyLock::new(|| {
    let mut exports = Exports::default();
    exports.export_fn("add", |_, (a, b): (Number, Number)| a + b);
    exports.export_fn("error", |_, (a, b): (Number, Number)| a + b);
    Engine::builder()
        .with_stdlib()
        .with_native_module("math", exports)
        .build()
});

/// PetitScript compiler and executor
#[derive(Parser)]
#[clap(about, version)]
struct Args {
    #[command(subcommand)]
    command: Subcommand,
}

#[derive(clap::Subcommand)]
enum Subcommand {
    /// Parse and compile a program without executing it
    ///
    /// Print the compiled assembly.
    #[clap(visible_aliases = ["c"])]
    Compile {
        /// Path to the input PetitScript file
        input: PathBuf,
        /// Path to write the output to
        ///
        /// If the path points to a directory, the file will be written to
        /// `output/{input}.psm`. If omitted, write to stdout.
        #[clap(long, short)]
        output: Option<PathBuf>,
    },
    /// Parse, compile, and execute a program
    #[clap(visible_aliases = ["x"])]
    Run {
        /// Path to a PetitScript file
        ///
        /// If the path is a `.psm` file, it will be treated as a PetitScript
        /// assembly file rather than PetitScript source code.
        input: PathBuf,
    },
}

fn main() -> ExitCode {
    let args = Args::parse();

    let renderer = Renderer::styled();
    match run(args) {
        Ok(()) => ExitCode::SUCCESS,
        Err(error) => {
            // Provide better output for parse/runtime errors
            if let Some(error) = error.downcast_ref().and_then(Error::as_report)
            {
                eprintln!("{}", renderer.render(&error.report()));
            } else {
                eprintln!("{error:#}");
            }
            ExitCode::FAILURE
        }
    }
}

fn run(args: Args) -> Result<(), Box<dyn StdError>> {
    match args.command {
        Subcommand::Compile { input, output } => {
            let source = Source::file(&input)?;
            let program = parse_program(source)?;
            let mut output = get_psm_output(&input, output)?;
            write!(&mut output, "{program:#}")?;
        }
        Subcommand::Run { input: path } => {
            let source = Source::file(&path)?;
            let program = parse_program(source)?;
            let world = ENGINE.instantiate(program);
            let exports = world.run()?;
            println!("Exported:\n{exports:#}");
        }
    }
    Ok(())
}

/// Parse a program from a file
///
/// Source could contain PS source or assembly code.
fn parse_program(source: Source) -> Result<Program, Error> {
    let program = if is_asm(&source) {
        Program::parse_asm(source)?
    } else {
        Program::parse(source)?
    };
    Ok(program)
}

/// Resolve a compilation output path to a `Write`
fn get_psm_output(
    input: &Path,
    output: Option<PathBuf>,
) -> io::Result<Box<dyn Write>> {
    if let Some(output) = output {
        // If output is a directory, infer the file name
        let path = if fs::metadata(&output).is_ok_and(|meta| meta.is_dir())
            && let Some(stem) = input.file_stem().and_then(OsStr::to_str)
        {
            output.join(format!("{stem}.{ASSEMBLY_EXTENSION}"))
        } else {
            output
        };
        Ok(Box::new(File::create(path)?))
    } else {
        Ok(Box::new(io::stdout()))
    }
}

/// Does the source point to a `.psm` file?
fn is_asm(source: &Source) -> bool {
    source.path().and_then(Path::extension)
        == Some(OsStr::new(ASSEMBLY_EXTENSION))
}
