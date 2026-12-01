use annotate_snippets::Renderer;
use clap::Parser;
use petitscript::{Engine, Error, Source};
use std::{path::PathBuf, process::ExitCode};

#[derive(Debug, Parser)]
struct Args {
    /// Path to a PetitScript file
    path: PathBuf,
    /// Don't execute the program
    ///
    /// This does nothing unless `--print-ast` or `--print-code` is use.
    #[arg(long)]
    no_execute: bool,
    /// Print the parsed abstract syntax tree
    #[arg(long)]
    print_ast: bool,
    /// Print the program's generated instructions
    #[arg(long)]
    print_code: bool,
}

fn main() -> ExitCode {
    let args = Args::parse();

    let renderer = Renderer::styled();
    match run(args) {
        Ok(()) => ExitCode::SUCCESS,
        Err(Error::Parse(parse_errors)) => {
            eprintln!("{}", renderer.render(&parse_errors.to_report()));
            ExitCode::FAILURE
        }
        Err(Error::Runtime(error)) => {
            eprintln!("{}", renderer.render(&[error.to_report()]));
            ExitCode::FAILURE
        }
        Err(error) => {
            eprintln!("{error}");
            ExitCode::FAILURE
        }
    }
}

fn run(args: Args) -> Result<(), petitscript::Error> {
    let source = Source::file(&args.path)?;
    let program = source.parse()?;

    // TODO print other modules as well
    if args.print_ast {
        println!("{:#?}", program.root_source());
    }
    if args.print_code {
        print!("{}", program.root());
    }
    if !args.no_execute {
        let engine = Engine::default();
        let world = engine.instantiate(program);
        let exports = world.run()?;
        println!("Exported:\n{exports:#}");
    }
    Ok(())
}
