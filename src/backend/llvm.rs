use std::{collections::HashMap, fs, io, path::Path};

use inkwell::{
    AddressSpace, OptimizationLevel,
    builder::Builder,
    context::Context,
    module::{Linkage, Module},
    targets::{
        CodeModel, FileType, InitializationConfig, RelocMode, Target, TargetMachine, TargetTriple,
    },
    types::BasicType,
    values::{BasicMetadataValueEnum, FunctionValue, GlobalValue, PointerValue},
};
use lasso::Rodeo;

use crate::{
    sema::context::{DefId, FuncId, ProcId, TypingContext},
    tast::program::{Block, Program},
};

pub struct LLVMContext<'ctx> {
    // This feels like a really weird way to do this
    ty_ctx: TypingContext,
    rodeo: Rodeo,

    context: &'ctx Context,
    builder: Builder<'ctx>,
    module: Module<'ctx>,
    machine: TargetMachine,

    variables: HashMap<DefId, PointerValue<'ctx>>,
    procedures: HashMap<ProcId, FunctionValue<'ctx>>,
    functions: HashMap<FuncId, FunctionValue<'ctx>>,

    init: FunctionValue<'ctx>,
    stdin: GlobalValue<'ctx>,
    stdout: GlobalValue<'ctx>,
    fputs_fn: FunctionValue<'ctx>,
}

impl<'ctx> LLVMContext<'ctx> {
    pub fn new(
        ty_ctx: TypingContext,
        rodeo: Rodeo,
        context: &'ctx Context,
        target_str: Option<&str>,
    ) -> Self {
        let builder = context.create_builder();
        let module = context.create_module("emil_module");

        let triple = match target_str {
            Some(target_str) => TargetTriple::create(target_str),
            None => {
                Target::initialize_native(&InitializationConfig::default())
                    .expect("failed to initialize native target");
                TargetMachine::get_default_triple()
            }
        };

        let target = Target::from_triple(&triple).expect("Unknown target specified");

        println!("triple: {}", triple.as_str().to_string_lossy());
        println!(
            "target: {} ({})",
            target.get_name().to_string_lossy(),
            target.get_description().to_string_lossy()
        );
        println!("host cpu: {}", TargetMachine::get_host_cpu_name().to_string());
        println!("cpu features: {}", TargetMachine::get_host_cpu_features().to_string());

        let machine = target
            .create_target_machine(
                &triple,
                "generic",
                "",
                OptimizationLevel::None,
                // TODO: Make this cross-platform?
                RelocMode::PIC,
                CodeModel::Default,
            )
            .unwrap();

        // Clang can deal with linking this in
        let i8_ptr = context.ptr_type(AddressSpace::default());
        let file_ptr = context.ptr_type(AddressSpace::default());

        let init_type = context.void_type().fn_type(&[], false);
        let init = module.add_function("emil_runtime__init", init_type, Some(Linkage::External));

        let fputs_type = context.i32_type().fn_type(&[i8_ptr.into(), file_ptr.into()], false);
        let fputs_fn = module.add_function("fputs", fputs_type, Some(Linkage::External));

        let stdin = module.add_global(file_ptr, None, "emil_runtime__stdin");
        let stdout = module.add_global(file_ptr, None, "emil_runtime__stdout");

        Self {
            ty_ctx,
            rodeo,
            context,
            builder,
            module,
            machine,

            variables: HashMap::new(),
            procedures: HashMap::new(),
            functions: HashMap::new(),

            init,
            stdin,
            stdout,
            fputs_fn,
        }
    }

    pub fn compile_program(&self, program: &Program, filename: &str) {
        let param_types = &[];
        self.module.set_source_file_name(filename);
        let program_entry_fn_type = self.context.i32_type().fn_type(param_types, false);
        let program_entry_fn = self.module.add_function("main", program_entry_fn_type, None);
        let basic_block = self.context.append_basic_block(program_entry_fn, "entry");
        self.builder.position_at_end(basic_block);
        self.builder.build_call(self.init, &[], "init-runtime").unwrap();
        let hello_world_msg =
            self.builder.build_global_string_ptr("Hello World!\n", "hello_world").unwrap();
        let stdout = self
            .builder
            .build_load(
                self.context.ptr_type(AddressSpace::default()),
                self.stdout.as_pointer_value(),
                "stdout-deref",
            )
            .unwrap();
        self.builder
            .build_call(
                self.fputs_fn,
                &[
                    BasicMetadataValueEnum::PointerValue(hello_world_msg.as_pointer_value()),
                    stdout.into(),
                ],
                "fputs-call",
            )
            .unwrap();
        self.compile_block(&program.block);
        self.builder.build_return(Some(&self.context.i32_type().const_int(0, false))).unwrap();
    }

    fn compile_block(&self, block: &Block) {}

    fn create_entry_block_alloca(
        &self,
        name: &str,
        ty: impl BasicType<'ctx>,
        fn_value: FunctionValue<'ctx>,
    ) -> PointerValue<'ctx> {
        let temp_builder = self.context.create_builder();
        let entry = fn_value.get_first_basic_block().unwrap();
        // Position temp builder within block, before first instruction if it exists
        match entry.get_first_instruction() {
            Some(first_instr) => temp_builder.position_before(&first_instr),
            None => temp_builder.position_at_end(entry),
        }
        temp_builder.build_alloca(ty, name).unwrap()
    }

    pub fn dump_module(&self) {
        println!("\nLLVM IR:\n{}", self.module.print_to_string().to_string());
    }

    pub fn dump_assembly(&self) {
        let buf = self
            .machine
            .write_to_memory_buffer(&self.module, FileType::Assembly)
            .expect("Failed to write asm");

        println!("\nAsm Repr:\n{}", str::from_utf8(buf.as_slice()).unwrap());
    }

    // Don't want to use LLVM to do any filesystem stuff
    pub fn write_obj_file(&self, output_path: impl AsRef<Path>) -> io::Result<()> {
        let buffer = self
            .machine
            .write_to_memory_buffer(&self.module, FileType::Object)
            .expect("Failed to generate object file");
        fs::write(output_path, buffer.as_slice())
    }
}
