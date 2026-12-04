use annotate_snippets::Renderer;
use clap::Parser;
use petitscript::{
    Engine, Source,
    error::{ParseErrors, RuntimeError},
};
use std::{
    error::Error as StdError,
    fs::File,
    io::{self, Write},
    path::PathBuf,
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
        /// File to write assembly code to
        ///
        /// If omitted, print to stdout. If the file already exists, it will be
        /// overwritten. PetitScript assembly files use the extension .psm
        #[clap(short)]
        out: Option<PathBuf>,
    },
    /// Parse, compile, and execute a program
    #[clap(visible_aliases = ["x"])]
    Run {
        /// Path to a PetitScript file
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
            if let Some(error) = error.downcast_ref::<ParseErrors>() {
                eprintln!("{}", renderer.render(&error.to_report()));
            } else if let Some(error) = error.downcast_ref::<RuntimeError>() {
                eprintln!("{}", renderer.render(&[error.to_report()]));
            } else {
                eprintln!("{error}");
            }
            ExitCode::FAILURE
        }
    }
}

fn run(args: Args) -> Result<(), Box<dyn StdError>> {
    match args.command {
        Subcommand::Compile { path, out } => {
            let source = Source::file(&path)?;
            let program = source.parse()?;
            let mut output: Box<dyn Write> = if let Some(path) = out {
                Box::new(File::create(path)?)
            } else {
                Box::new(io::stdout())
            };
            write!(output, "{program}")?;
        }
        Subcommand::Run { path } => {
            let source = Source::file(&path)?;
            let program = source.parse()?;
            let world = ENGINE.instantiate(program);
            let exports = world.run()?;
            println!("Exported:\n{exports:#}");
        }
    }
    Ok(())
}
