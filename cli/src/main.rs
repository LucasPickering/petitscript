use annotate_snippets::Renderer;
use clap::Parser;
use petitscript::{
    Engine, Program, Source,
    error::{AssemblyError, ParseErrors, RuntimeError},
};
use std::{
    error::Error as StdError,
    ffi::OsStr,
    fs::File,
    io::{self, Write},
    path::{Path, PathBuf},
    process::ExitCode,
    sync::LazyLock,
};

static ENGINE: LazyLock<Engine> = LazyLock::new(Engine::default);

type BoxError = Box<dyn 'static + StdError>;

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
        /// Path to a PetitScript file
        path: PathBuf,
        /// File to write assembly code to
        ///
        /// If omitted, print to stdout. If the file already exists, it will be
        /// overwritten. PetitScript assembly files use the extension `.psm`.
        #[clap(short)]
        out: Option<PathBuf>,
    },
    /// Parse, compile, and execute a program
    #[clap(visible_aliases = ["x"])]
    Run {
        /// Path to a PetitScript file
        ///
        /// If the path is a `.psm` file, it will be treated as a PetitScript
        /// assembly file rather than PetitScript source code.
        path: PathBuf,
    },
}

fn main() -> ExitCode {
    let args = Args::parse();

    let renderer = Renderer::styled();
    match run(args) {
        Ok(()) => ExitCode::SUCCESS,
        Err(error) => {
            // Provide better output for parse/runtime errors
            // TODO make a trait for reporting
            if let Some(error) = error.downcast_ref::<ParseErrors>() {
                eprintln!("{}", renderer.render(&error.to_report()));
            } else if let Some(error) = error.downcast_ref::<RuntimeError>() {
                eprintln!("{}", renderer.render(&[error.to_report()]));
            } else if let Some(error) = error.downcast_ref::<AssemblyError>() {
                eprintln!("{}", renderer.render(&[error.to_report()]));
            } else {
                eprintln!("{error}");
            }
            ExitCode::FAILURE
        }
    }
}

fn run(args: Args) -> Result<(), BoxError> {
    match args.command {
        Subcommand::Compile { path, out } => {
            let source = Source::file(&path)?;
            let program = parse_program(source)?;
            let mut output: Box<dyn Write> = if let Some(path) = out {
                Box::new(File::create(path)?)
            } else {
                Box::new(io::stdout())
            };
            write!(output, "{program}")?;
        }
        Subcommand::Run { path } => {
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
fn parse_program(source: Source) -> Result<Program, BoxError> {
    let program =
        if source.path().and_then(Path::extension) == Some(OsStr::new("psm")) {
            Program::parse_asm(source)?
        } else {
            Program::parse(source)?
        };
    Ok(program)
}
