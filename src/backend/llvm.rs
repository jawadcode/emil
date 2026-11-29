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
    values::{BasicMetadataValueEnum, FunctionValue, PointerValue},
};

use crate::{
    sema::context::{DefId, FuncId, ProcId, TypingContext},
    tast::program::Program,
};

pub struct LLVMContext<'ctx> {
    // This feels like a really weird way to do this
    ty_ctx: TypingContext,

    context: &'ctx Context,
    builder: Builder<'ctx>,
    module: Module<'ctx>,
    machine: TargetMachine,

    variables: HashMap<DefId, PointerValue<'ctx>>,
    procedures: HashMap<ProcId, FunctionValue<'ctx>>,
    functions: HashMap<FuncId, FunctionValue<'ctx>>,

    puts_fn: FunctionValue<'ctx>,
}

impl<'ctx> LLVMContext<'ctx> {
    pub fn new(ty_ctx: TypingContext, context: &'ctx Context, target_str: Option<&str>) -> Self {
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
        let puts_type = context.i32_type().fn_type(&[i8_ptr.into()], false);
        let puts_fn = module.add_function("puts", puts_type, Some(Linkage::External));

        Self {
            ty_ctx,
            context,
            builder,
            module,
            machine,
            variables: HashMap::new(),
            procedures: HashMap::new(),
            functions: HashMap::new(),
            puts_fn,
        }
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

    // I am _not_ letting LLVM touch the filesystem
    pub fn write_obj_file(&self, output_path: impl AsRef<Path>) -> io::Result<()> {
        let buffer = self
            .machine
            .write_to_memory_buffer(&self.module, FileType::Object)
            .expect("Failed to generate object file");
        fs::write(output_path, buffer.as_slice())
    }

    pub fn compile_program(&self, _program: &Program) {
        let param_types = &[];
        let program_type = self.context.i32_type().fn_type(param_types, false);
        let program = self.module.add_function("main", program_type, None);
        let basic_block = self.context.append_basic_block(program, "entry");
        self.builder.position_at_end(basic_block);
        let hello_world_msg =
            self.builder.build_global_string_ptr("Hello World!", "hello_world").unwrap();
        self.builder
            .build_call(
                self.puts_fn,
                &[BasicMetadataValueEnum::PointerValue(hello_world_msg.as_pointer_value())],
                "puts-call",
            )
            .unwrap();
        self.builder.build_return(Some(&self.context.i32_type().const_int(0, false))).unwrap();
    }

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
}
