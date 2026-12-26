#![allow(unused)]

use std::{env, fs, path::PathBuf, process};

use parser::{ParserState, program::program};
use sema::Analyser;

mod ast;
mod backend;
mod lexer;
mod parser;
mod sema;
mod tast;
mod utils;

use crate::{backend::compile_llvm, tast::pretty::ProgCtx, utils::pretty_print::wrap};

use clap::{Parser, Subcommand, ValueEnum};

#[derive(Parser)]
#[command(version, propagate_version = true, about, long_about = None)]
struct Config {
    /// The compile target
    #[arg(value_enum, short, long, default_value_t = OutputType::Obj)]
    target: OutputType,

    /// The path to write compiler output to
    #[arg(short, long)]
    output: Option<PathBuf>,

    /// Dump the Typed AST representation
    #[arg(short, long)]
    dump_tast: bool,

    input: PathBuf,
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, ValueEnum)]
enum OutputType {
    LlvmIr,
    Asm,
    Obj,
}

fn main() {
    let config = Config::parse();

    let source_path_string = config.input.to_string_lossy();
    let source_content = fs::read_to_string(&config.input).unwrap();

    let mut parser = ParserState::new(&source_content);

    match program(&mut parser) {
        Ok(program) => {
            println!("Parse Result:\n{:?}", program.clone());
            println!();
            let mut analyser = Analyser::new(parser.yeehaw());
            let result = analyser.check_program(&program.node);
            println!("\nElaborating...");
            match result {
                Ok(program) => {
                    let (ty_ctx, rodeo) = analyser.kaboom();
                    if config.dump_tast {
                        println!(
                            "Typed AST:\n{}",
                            wrap(ProgCtx { ty_ctx: &ty_ctx, rodeo: &rodeo }, &program, None)
                        );
                    }
                    compile_llvm(
                        &program,
                        &config.input.file_name().unwrap().to_string_lossy(),
                        ty_ctx,
                        rodeo,
                        "test.o",
                    );
                }
                Err(err) => {
                    analyser.print_error(err, &source_path_string, &source_content);
                    process::exit(1)
                }
            }
        }
        Err(err) => {
            parser.print_error(err, &source_path_string);
            process::exit(1)
        }
    }
}
