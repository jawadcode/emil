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

fn main() {
    let mut args = env::args();
    let exec_name = args.next().unwrap();
    let source_path = {
        let help = format!("usage: {exec_name} <input file>");
        PathBuf::from(args.next().expect(&help))
    };

    let source_content = fs::read_to_string(&source_path).unwrap();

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
                    println!(
                        "Typed AST:\n{}",
                        wrap(ProgCtx { ty_ctx: &ty_ctx, rodeo: &rodeo }, &program, None)
                    );
                    compile_llvm(
                        &program,
                        &source_path.file_name().unwrap().to_string_lossy(),
                        ty_ctx,
                        rodeo,
                        "test.o",
                    );
                }
                Err(err) => {
                    analyser.print_error(err, &source_path.to_string_lossy(), &source_content);
                    process::exit(1)
                }
            }
        }
        Err(err) => {
            parser.print_error(err, &source_path.to_string_lossy());
            process::exit(1)
        }
    }
}
