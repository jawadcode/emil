use std::path::Path;

use inkwell::context::Context;

use crate::{backend::llvm::LLVMContext, sema::context::TypingContext, tast::program::Program};

mod llvm;

pub fn compile_llvm(program: &Program, ty_ctx: TypingContext, out_path: impl AsRef<Path>) {
    let context = Context::create();
    let compiler = LLVMContext::new(ty_ctx, &context, None);
    compiler.compile_program(program);
    compiler.dump_module();
    compiler.dump_assembly();
    compiler.write_obj_file(out_path).unwrap();
}
