#[cfg(feature = "debug")]
mod debug;

use annotate_snippets::Renderer;
use clap::Parser;
use petitscript::{
    Engine, Exports, Program, Source, error::Error, value::Number,
};
use std::{
    env,
    ffi::OsStr,
    fs::{self, File},
    io::{self, Write},
    path::{Path, PathBuf},
    process::ExitCode,
    sync::LazyLock,
};
use tracing::level_filters::LevelFilter;
use tracing_subscriber::{
    filter::Targets, fmt::format::FmtSpan, layer::SubscriberExt,
    util::SubscriberInitExt,
};

/// File extension for PetitScript assembly
const ASSEMBLY_EXTENSION: &str = "psm";
static ENGINE: LazyLock<Engine> = LazyLock::new(|| {
    let mut exports = Exports::default();
    exports.export_fn("add", |_, (a, b): (Number, Number)| a + b);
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
    initialize_tracing();
    match args.command {
        Subcommand::Compile { input, output } => {
            let source = Source::file(&input)?;
            let program = parse_program(source)?;
            let mut output = get_psm_output(&input, output).expect("TODO");
            write!(&mut output, "{program:#}").expect("TODO");
        }
        #[cfg(feature = "debug")]
        Subcommand::Debug { host, port } => debug::debug(host, port),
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

/// Set up tracing to stdout
fn initialize_tracing() {
    let targets = match env::var("RUST_LOG") {
        Ok(env_var) => env_var.parse::<Targets>().unwrap(),
        Err(_) => Targets::new().with_default(LevelFilter::INFO),
    };
    let subscriber = tracing_subscriber::fmt::layer()
        .with_writer(io::stderr)
        .with_target(true)
        .with_span_events(FmtSpan::NONE)
        .without_time();
    tracing_subscriber::registry()
        .with(targets)
        .with(subscriber)
        .init();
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

/// Resolve a compilation output path to a `Write`
fn get_psm_output(
    input: &Path,
    output: Option<PathBuf>,
) -> io::Result<Box<dyn Write>> {
    if let Some(output) = output {
        // If output is a directory, infer the file name
        let output = if fs::metadata(&output)?.is_dir()
            && let Some(stem) = input.file_stem().and_then(OsStr::to_str)
        {
            output.join(format!("{stem}.{ASSEMBLY_EXTENSION}"))
        } else {
            output
        };
        Ok(Box::new(File::create(output)?))
    } else {
        Ok(Box::new(io::stdout()))
    }
}

/// Does the source point to a `.psm` file?
fn is_asm(source: &Source) -> bool {
    source.path().and_then(Path::extension)
        == Some(OsStr::new(ASSEMBLY_EXTENSION))
}
