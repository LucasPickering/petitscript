#[cfg(feature = "debug")]
mod debug;

use annotate_snippets::Renderer;
use clap::Parser;
use petitscript::{Engine, Program, Source, error::Error};
use std::{
    ffi::OsStr,
    path::{Path, PathBuf},
    process::ExitCode,
    sync::LazyLock,
};

static ENGINE: LazyLock<Engine> = LazyLock::new(Engine::default);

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
    },
    /// Start a Debug Adapter Protocol server
    ///
    /// TODO explain usage
    #[cfg(feature = "debug")]
    Debug {
        /// TCP host to bind to
        #[clap(long, default_value_t = "127.0.0.1".into())]
        host: String,
        /// TCP port to bind to
        #[clap(long, default_value_t = 6543)]
        port: u16,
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
            if let Some(error) = error.as_report() {
                eprintln!("{}", renderer.render(&error.report()));
            } else {
                eprintln!("{error:#}");
            }
            ExitCode::FAILURE
        }
    }
}

fn run(args: Args) -> Result<(), Error> {
    match args.command {
        Subcommand::Compile { path } => {
            let source = Source::file(&path)?;
            let program = parse_program(source)?;
            print!("{program}");
        }
        #[cfg(feature = "debug")]
        Subcommand::Debug { host, port } => debug::debug(host, port),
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
fn parse_program(source: Source) -> Result<Program, Error> {
    let program = if cfg!(feature = "debug") && is_asm(&source) {
        Program::parse_asm(source)?
    } else {
        Program::parse(source)?
    };
    Ok(program)
}

/// Does the source point to a `.psm` file?
fn is_asm(source: &Source) -> bool {
    source.path().and_then(Path::extension) == Some(OsStr::new("psm"))
}
