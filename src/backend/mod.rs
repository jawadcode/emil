use std::path::Path;

use inkwell::context::Context;
use lasso::Rodeo;

use crate::{
    backend::llvm::LLVMContext,
    sema::context::{self, TypingContext},
    tast::program::Program,
};

mod llvm;

pub fn compile_llvm(
    program: &Program,
    filename: &str,
    ty_ctx: TypingContext,
    rodeo: Rodeo,
    out_path: impl AsRef<Path>,
) {
    let context = Context::create();
    let mut compiler = LLVMContext::new(&context, ty_ctx, rodeo, None);
    compiler.compile_program(program, filename);
    compiler.dump_module();
    compiler.dump_assembly();
    let llir_out_path = out_path.as_ref().with_extension("ll");
    compiler.write_llir_module(llir_out_path).unwrap();
    compiler.write_obj_file(out_path).unwrap();
}
