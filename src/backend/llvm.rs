use std::{collections::HashMap, fs, io, path::Path};

use inkwell::{
    basic_block::BasicBlock,
    builder::Builder,
    context::Context,
    module::{Linkage, Module},
    passes::PassBuilderOptions,
    targets::{
        CodeModel, FileType, InitializationConfig, RelocMode, Target, TargetData, TargetMachine,
        TargetTriple,
    },
    types::{BasicMetadataTypeEnum, BasicType, BasicTypeEnum, IntType, PointerType},
    values::{BasicValueEnum, FunctionValue, GlobalValue, IntValue, PointerValue},
    AddressSpace, IntPredicate, OptimizationLevel,
};
use lasso::Rodeo;
use pastey::paste;

use crate::{
    ast::UnspanIdent,
    sema::{
        builtins::BuiltinVar,
        context::{
            DefId, DefKind, DefPoint, OrdinalTypeId, ParamId, ParamIter, ParamKind, ParamType,
            StringId, TypeId, TypeKind, TypingContext, WithRecordVarId,
        },
    },
    tast::{
        expr::{Arg, BinOp, Expr, Place},
        program::{Block, FuncSig, ProcSig, Program, RoutineDecl},
        stmt::{ForDirection, MaybeLabelledStmt, Stmt, WriteParam},
        Typed,
    },
};

pub struct LLVMContext<'a, 'ctx> {
    // This feels like a really weird way to do this
    ty_ctx: &'a TypingContext,
    rodeo: &'a Rodeo,

    context: &'ctx Context,
    builder: Builder<'ctx>,
    module: Module<'ctx>,
    machine: TargetMachine,
    target_data: TargetData,

    types: HashMap<TypeId, BasicTypeEnum<'ctx>>,
    strings: HashMap<StringId, GlobalValue<'ctx>>,
    variables: HashMap<DefId, PointerValue<'ctx>>,

    ptr_type: PointerType<'ctx>,
    ptr_size_type: IntType<'ctx>,

    zero: IntValue<'ctx>,

    init: FunctionValue<'ctx>,
    write_int: FunctionValue<'ctx>,
    write_real: FunctionValue<'ctx>,
    write_bool: FunctionValue<'ctx>,
    write_char: FunctionValue<'ctx>,
    write_string: FunctionValue<'ctx>,
    write_newline: FunctionValue<'ctx>,

    stdin: GlobalValue<'ctx>,
    stdout: GlobalValue<'ctx>,
    stderr: GlobalValue<'ctx>,
}

impl<'a, 'ctx> LLVMContext<'a, 'ctx> {
    pub fn new(
        context: &'ctx Context,
        ty_ctx: &'a TypingContext,
        rodeo: &'a Rodeo,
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
        let target_data = machine.get_target_data();

        let ptr_type = context.ptr_type(AddressSpace::default()).into();
        // Purely for demonstrative reasons
        let (i8_ptr, file_ptr) = (ptr_type, ptr_type);
        let ptr_size_type = context.ptr_sized_int_type(&machine.get_target_data(), None);

        let init_type = context.void_type().fn_type(&[], false);
        let init = module.add_function("emil_runtime__init", init_type, Some(Linkage::External));

        let write_int_type =
            context.void_type().fn_type(&[file_ptr, context.i64_type().into()], false);
        let write_int =
            module.add_function("emil_runtime__write_int", write_int_type, Some(Linkage::External));

        let write_real_type =
            context.void_type().fn_type(&[file_ptr, context.f64_type().into()], false);
        let write_real = module.add_function(
            "emil_runtime__write_real",
            write_real_type,
            Some(Linkage::External),
        );

        let write_bool_type =
            context.void_type().fn_type(&[file_ptr, context.i8_type().into()], false);
        let write_bool = module.add_function(
            "emil_runtime__write_bool",
            write_bool_type,
            Some(Linkage::External),
        );

        let write_char_type =
            context.void_type().fn_type(&[file_ptr, context.i8_type().into()], false);
        let write_char = module.add_function(
            "emil_runtime__write_char",
            write_char_type,
            Some(Linkage::External),
        );

        let write_string_type =
            context.void_type().fn_type(&[file_ptr.into(), i8_ptr, ptr_size_type.into()], false);
        let write_string = module.add_function(
            "emil_runtime__write_string",
            write_string_type,
            Some(Linkage::External),
        );

        let write_newline_type = context.void_type().fn_type(&[file_ptr.into()], false);
        let write_newline = module.add_function(
            "emil_runtime__write_newline",
            write_newline_type,
            Some(Linkage::External),
        );

        let file_ptr = context.ptr_type(AddressSpace::default());
        let stdin = module.add_global(file_ptr, None, "emil_runtime__stdin");
        let stdout = module.add_global(file_ptr, None, "emil_runtime__stdout");
        let stderr = module.add_global(file_ptr, None, "emil_runtime__stderr");

        Self {
            ty_ctx,
            rodeo,
            context,
            builder,
            module,
            machine,
            target_data,

            types: HashMap::new(),
            strings: HashMap::new(),
            variables: HashMap::new(),
            // procedures: HashMap::new(),
            // functions: HashMap::new(),
            ptr_type: context.ptr_type(AddressSpace::default()),
            ptr_size_type,

            zero: context.i64_type().const_zero(),

            init,
            write_int,
            write_real,
            write_bool,
            write_char,
            write_string,
            write_newline,

            stdin,
            stdout,
            stderr,
        }
    }

    pub fn compile_program(&mut self, program: &Program, filename: &str) {
        let param_types = &[];
        self.module.set_source_file_name(filename);
        let program_entry_fn_type = self.context.i32_type().fn_type(param_types, false);
        let program_entry_fn = self.module.add_function("main", program_entry_fn_type, None);
        let program_entry = self.context.append_basic_block(program_entry_fn, "entry");
        self.builder.position_at_end(program_entry);
        self.init_strings();
        self.builder.build_call(self.init, &[], "init-runtime").unwrap();
        self.compile_block(&program.block, program_entry_fn, None);
        self.builder.position_at_end(program_entry_fn.get_last_basic_block().unwrap());
        self.builder.build_return(Some(&self.context.i32_type().const_int(0, false))).unwrap();
        // self.module.run_passes("default<O3>", &self.machine, PassBuilderOptions::create()).unwrap();
    }

    fn compile_block(
        &mut self,
        block: &Block,
        prog_entry: FunctionValue<'ctx>,
        ret_var: Option<PointerValue<'ctx>>,
    ) {
        // Constants are already resolved during elaboration, since it's required to perform semantic analysis
        let Block { label_decls, const_defs: _, type_defs, var_decls, routine_decls, stmts } =
            block;

        for var_decl in var_decls {
            let r#type = self.get_or_intern_type(var_decl.r#type);
            let name = format!("var-{}", self.rodeo.resolve(&var_decl.name));
            let var = self.create_entry_block_alloca(&name, r#type, prog_entry);
            self.variables.insert(var_decl.def, var);
        }

        for routine_decl in routine_decls {
            self.compile_routine(routine_decl);
            self.builder.position_at_end(prog_entry.get_last_basic_block().unwrap());
        }

        let body_block = self.context.append_basic_block(prog_entry, "body");
        self.builder.build_unconditional_branch(body_block).unwrap();
        self.builder.position_at_end(body_block);
        self.compile_compound_stmt(stmts, ret_var);
    }

    fn compile_compound_stmt(
        &mut self,
        stmts: &[MaybeLabelledStmt],
        ret_var: Option<PointerValue<'ctx>>,
    ) {
        for stmt in stmts {
            self.compile_stmt(stmt, ret_var);
        }
    }

    fn compile_routine(&mut self, routine_decl: &RoutineDecl) -> FunctionValue<'ctx> {
        match routine_decl {
            RoutineDecl::ProcFwd(sig) => self.compile_proc_sig(sig),
            RoutineDecl::ProcImpl { name, def, body } => {
                let DefPoint::UserDef { kind: DefKind::Proc(sig), .. } =
                    self.ty_ctx.get_def((*def).into())
                else {
                    unreachable!()
                };
                let name_res = self.rodeo.resolve(name).to_owned();
                let proc = self.module.get_function(&name_res).unwrap();
                let params = ParamIter::from(&sig.params).collect::<Vec<_>>();
                self.compile_routine_body(&name_res, &params, proc, body, None);
                proc
            }
            RoutineDecl::WholeProc { sig, body } => {
                let proc = self.compile_proc_sig(sig);
                let name = self.rodeo.resolve(&sig.name).to_owned();
                self.compile_routine_body(&name, &sig.params, proc, body, None);
                proc
            }
            RoutineDecl::FuncFwd(sig) => self.compile_func_sig(sig),
            RoutineDecl::FuncImpl { name, def, body } => {
                let DefPoint::UserDef { kind: DefKind::Func(sig), .. } =
                    self.ty_ctx.get_def((*def).into())
                else {
                    unreachable!()
                };
                let name_res = self.rodeo.resolve(name).to_owned();
                let func = self.module.get_function(&name_res).unwrap();
                let params = ParamIter::from(&sig.params).collect::<Vec<_>>();
                self.compile_routine_body(&name_res, &params, func, body, Some(sig.result));
                func
            }
            RoutineDecl::WholeFunc { sig, body } => {
                let func = self.compile_func_sig(sig);
                let name = self.rodeo.resolve(&sig.name).to_owned();
                self.compile_routine_body(&name, &sig.params, func, body, Some(sig.result));
                func
            }
        }
    }

    fn compile_proc_sig(&mut self, sig: &ProcSig) -> FunctionValue<'ctx> {
        let ProcSig { name, def, params } = sig;
        let param_types = self.convert_params(params);
        let proc_type = self.context.void_type().fn_type(&param_types, false);
        let proc = self.module.add_function(self.rodeo.resolve(name), proc_type, None);
        let param_names = params.iter().map(|param| {
            let DefPoint::UserDef { name, .. } = self.ty_ctx.get_def((*param).into()) else {
                unreachable!()
            };
            self.rodeo.resolve(name)
        });
        for (param, param_name) in proc.get_param_iter().zip(param_names) {
            param.set_name(param_name);
        }
        proc
    }

    fn compile_func_sig(&mut self, sig: &FuncSig) -> FunctionValue<'ctx> {
        let FuncSig { name, def, params, result } = sig;
        let param_types = self.convert_params(params);
        let func_type = self.get_or_intern_type(*result).fn_type(&param_types, false);
        self.module.add_function(self.rodeo.resolve(name), func_type, None)
    }

    fn compile_routine_body(
        &mut self,
        name: &str,
        params: &[ParamId],
        routine_value: FunctionValue<'ctx>,
        body: &Block,
        result_type: Option<TypeId>,
    ) {
        let bb = self.context.append_basic_block(routine_value, "routine-entry");
        self.builder.position_at_end(bb);

        for (param_value, param) in routine_value.get_param_iter().zip(params.iter()) {
            let def = (*param).into();
            let DefPoint::UserDef { name, kind: DefKind::Param { kind, routine }, .. } =
                self.ty_ctx.get_def(def)
            else {
                unreachable!()
            };

            // Do something different for arrays and structs, prolly memcpy from the pointer that was passed
            match kind {
                &ParamKind::Value(ParamType::TypeIdent(r#type)) => {
                    let type_res = self.get_or_intern_type(r#type);
                    let name = format!("param-{}", self.rodeo.resolve(name));
                    let alloca = self.create_entry_block_alloca(&name, type_res, routine_value);
                    match self.ty_ctx.get_type(r#type) {
                        TypeKind::Array { .. } | TypeKind::Record { .. } => {
                            let alignment = self.target_data.get_abi_alignment(&type_res);
                            let size_bytes = self.target_data.get_abi_size(&type_res);
                            let size_value = self.context.i64_type().const_int(size_bytes, false);
                            self.builder
                                .build_memcpy(
                                    alloca,
                                    alignment,
                                    param_value.into_pointer_value(),
                                    alignment,
                                    size_value,
                                )
                                .unwrap();
                        }
                        _ => {
                            self.builder.build_store(alloca, param_value).unwrap();
                        }
                    }
                    self.variables.insert(def, alloca);
                }
                ParamKind::Var(ParamType::TypeIdent(_))
                | ParamKind::Proc(_)
                | ParamKind::Func { .. } => {
                    self.variables.insert(def, param_value.into_pointer_value());
                }
                _ => unimplemented!(),
            }
        }

        if let Some(result_type) = result_type {
            let result_type = self.get_or_intern_type(result_type);
            let ret_var_name = format!("ret-{}", routine_value.get_name().to_string_lossy());
            let alloca = self.create_entry_block_alloca(&ret_var_name, result_type, routine_value);
            self.compile_block(body, routine_value, Some(alloca));
            let ret_val = self.builder.build_load(result_type, alloca, "load-ret-value").unwrap();
            self.builder.build_return(Some(&ret_val)).unwrap();
        }
        // If procedure
        else {
            self.compile_block(body, routine_value, None);
            self.builder.build_return(None).unwrap();
        }
    }

    fn convert_params(&mut self, params: &[ParamId]) -> Vec<BasicMetadataTypeEnum<'ctx>> {
        params
            .iter()
            .map(|param| match self.ty_ctx.get_def((*param).into()) {
                DefPoint::UserDef { name, kind: DefKind::Param { kind, routine }, span } => {
                    match kind {
                        ParamKind::Value(ParamType::TypeIdent(ty)) => {
                            if let TypeKind::Array { .. } | TypeKind::Record { .. } =
                                self.ty_ctx.get_type(*ty)
                            {
                                self.ptr_type.into()
                            } else {
                                self.get_or_intern_type(*ty).into()
                            }
                        }
                        ParamKind::Var(ParamType::TypeIdent(_))
                        | ParamKind::Proc(_)
                        | ParamKind::Func { .. } => self.ptr_type.into(),
                        _ => unimplemented!(),
                    }
                }
                _ => unreachable!(),
            })
            .collect::<Vec<_>>()
    }

    fn compile_stmt(&mut self, stmt: &MaybeLabelledStmt, ret_var: Option<PointerValue<'ctx>>) {
        match &stmt.stmt {
            Stmt::Empty => (),
            Stmt::Assign { var, value } => {
                let var = self.compile_place(var.as_ref());
                let value = self.compile_expr(value.as_ref());
                self.builder.build_store(var.into_pointer_value(), value).unwrap();
            }
            Stmt::SetReturn(value) => {
                let ret_val = self.compile_expr(value.as_ref());
                self.builder.build_store(ret_var.unwrap(), ret_val).unwrap();
            }
            Stmt::ReadCall(places) => todo!(),
            Stmt::ReadlnCall(places) => todo!(),
            Stmt::WriteCall(write_params) => todo!(),
            Stmt::WritelnCall(file_var, write_params) => {
                self.compile_writeln_call(file_var.as_ref(), write_params)
            }
            Stmt::ProcCall { name, def, args } => {
                let proc = self.module.get_function(self.rodeo.resolve(&name.node)).unwrap();
                self.compile_call(proc, args);
            }
            Stmt::Goto(_) => todo!(),
            Stmt::Compound(stmts) => self.compile_compound_stmt(stmts, ret_var),
            Stmt::If { cond, then, r#else } => {
                self.compile_if_then(cond.as_ref(), then.as_ref(), r#else.as_deref(), ret_var)
            }
            Stmt::Case { index, cases } => todo!(),
            Stmt::While { cond, body } => self.compile_while_loop(cond.as_ref(), body, ret_var),
            Stmt::Repeat { body, cond } => self.compile_repeat_until(body, cond.as_ref(), ret_var),
            Stmt::For { control_var, control_var_def, from, direction, to, body } => self
                .compile_for_loop(
                    control_var,
                    *control_var_def,
                    from.as_ref(),
                    *direction,
                    to.as_ref(),
                    body,
                    ret_var,
                ),
            Stmt::With { vars, body } => self.compile_with_stmt(vars, body),
        }
    }

    fn compile_if_then(
        &mut self,
        cond: Typed<&Expr>,
        then: &MaybeLabelledStmt,
        r#else: Option<&MaybeLabelledStmt>,
        ret_var: Option<PointerValue<'ctx>>,
    ) {
        let cond_res = self.compile_expr(cond);

        let current_fun = self.builder.get_insert_block().and_then(|bb| bb.get_parent()).unwrap();

        let then_block = self.context.append_basic_block(current_fun, "if-then");
        // These will need to be moved
        let else_block = self.context.append_basic_block(current_fun, "if-else");
        let merge_block = self.context.append_basic_block(current_fun, "if-merge");

        self.builder
            .build_conditional_branch(cond_res.into_int_value(), then_block, else_block)
            .unwrap();

        self.builder.position_at_end(then_block);
        self.compile_stmt(then, ret_var);
        self.builder.build_unconditional_branch(merge_block).unwrap();

        else_block.move_after(current_fun.get_last_basic_block().unwrap()).unwrap();
        self.builder.position_at_end(else_block);

        if let Some(r#else) = r#else {
            self.compile_stmt(r#else, ret_var);
            self.builder.build_unconditional_branch(merge_block).unwrap();
        }

        merge_block.move_after(current_fun.get_last_basic_block().unwrap()).unwrap();
        self.builder.position_at_end(merge_block);
    }

    fn compile_while_loop(
        &mut self,
        cond: Typed<&Expr>,
        body: &MaybeLabelledStmt,
        ret_var: Option<PointerValue<'ctx>>,
    ) {
        let fun = self.builder.get_insert_block().and_then(BasicBlock::get_parent).unwrap();

        let cond_block = self.context.append_basic_block(fun, "while-loop-cond");
        self.builder.build_unconditional_branch(cond_block).unwrap();
        self.builder.position_at_end(cond_block);
        let cond = self.compile_expr(cond);

        // Need to move these
        let body_block = self.context.append_basic_block(fun, "while-loop-body");
        let post = self.context.append_basic_block(fun, "while-loop-post");
        self.builder.build_conditional_branch(cond.into_int_value(), body_block, post).unwrap();

        body_block.move_after(cond_block).unwrap();
        self.builder.position_at_end(body_block);
        self.compile_stmt(body, ret_var);
        self.builder.build_unconditional_branch(cond_block).unwrap();

        post.move_after(body_block).unwrap();
        self.builder.position_at_end(post);
    }

    fn compile_repeat_until(
        &mut self,
        body: &[MaybeLabelledStmt],
        cond: Typed<&Expr>,
        ret_var: Option<PointerValue<'ctx>>,
    ) {
        let fun = self.builder.get_insert_block().and_then(BasicBlock::get_parent).unwrap();

        let body_block = self.context.append_basic_block(fun, "repeat-until-body");
        self.builder.build_unconditional_branch(body_block).unwrap();
        self.builder.position_at_end(body_block);
        self.compile_compound_stmt(body, ret_var);
        // Needs to be moved
        let cond_block = self.context.append_basic_block(fun, "repeat-until-cond");
        self.builder.build_unconditional_branch(cond_block).unwrap();

        cond_block.move_after(body_block).unwrap();
        let post = self.context.append_basic_block(fun, "repeat-until-post");
        self.builder.position_at_end(cond_block);
        let cond_value = self.compile_expr(cond).into_int_value();
        self.builder.build_conditional_branch(cond_value, post, body_block).unwrap();

        self.builder.position_at_end(post);
    }

    fn compile_for_loop(
        &mut self,
        (_, _): &(OrdinalTypeId, UnspanIdent),
        control_var_def: DefId,
        from: Typed<&Expr>,
        direction: ForDirection,
        to: Typed<&Expr>,
        body: &MaybeLabelledStmt,
        ret_var: Option<PointerValue<'ctx>>,
    ) {
        let fun = self.builder.get_insert_block().and_then(BasicBlock::get_parent).unwrap();
        let counter_store = self.variables[&control_var_def];

        let from_value = self.compile_expr(from).into_int_value();
        self.builder.build_store(counter_store, from_value).unwrap();
        let to_value = self.compile_expr(to).into_int_value();

        let cond = self.context.append_basic_block(fun, "for-loop-cond");
        self.builder.build_unconditional_branch(cond).unwrap();
        self.builder.position_at_end(cond);
        let counter = self
            .builder
            .build_load(self.context.i64_type(), counter_store, "loop-var-load")
            .unwrap()
            .into_int_value();
        let proceed: IntValue = match direction {
            ForDirection::To => self.builder.build_int_compare(
                IntPredicate::SLE,
                counter,
                to_value,
                "loop-var-check",
            ),
            ForDirection::DownTo => self.builder.build_int_compare(
                IntPredicate::SGE,
                counter,
                to_value,
                "loop-var-check",
            ),
        }
        .unwrap();

        // These need to be moved
        let body_block = self.context.append_basic_block(fun, "for-loop-body");
        let post = self.context.append_basic_block(fun, "for-loop-post");

        self.builder.build_conditional_branch(proceed, body_block, post).unwrap();

        body_block.move_after(cond).unwrap();
        self.builder.position_at_end(body_block);
        self.compile_stmt(body, ret_var);
        let proceed = self
            .builder
            .build_int_compare(IntPredicate::EQ, counter, to_value, "for-loop-check")
            .unwrap();
        // Needs to be moved
        let next = self.context.append_basic_block(fun, "for-loop-next");
        self.builder.build_conditional_branch(proceed, post, next).unwrap();

        next.move_after(body_block).unwrap();
        self.builder.position_at_end(next);
        let one = self.context.i64_type().const_int(1, false);
        let next_value = match direction {
            ForDirection::To => self.builder.build_int_nsw_add(counter, one, "for-loop-incr"),
            ForDirection::DownTo => self.builder.build_int_nsw_sub(counter, one, "for-loop-decr"),
        }
        .unwrap();
        self.builder.build_store(counter_store, next_value).unwrap();
        self.builder.build_unconditional_branch(cond).unwrap();

        post.move_after(next).unwrap();
        self.builder.position_at_end(post);
        match direction {
            ForDirection::To => {}
            ForDirection::DownTo => {}
        }
    }

    fn compile_with_stmt(
        &mut self,
        vars: &[(Typed<Place>, WithRecordVarId)],
        body: &MaybeLabelledStmt,
    ) {
        todo!()
        // for (var, def) in vars {
        //     let var_res = self.compile_var(var.as_ref());
        // }
    }

    fn compile_place(&mut self, var: Typed<&Place>) -> BasicValueEnum<'ctx> {
        match var.node {
            Place::BuiltinVar(bv) => match bv {
                BuiltinVar::Input => self.stdin.as_pointer_value().into(),
                BuiltinVar::Output => self.stdout.as_pointer_value().into(),
            },
            Place::Plain { name, def } => (*self.variables.get(&def).unwrap()).into(),
            &Place::ValueParam { name, param } | &Place::VarParam { name, param } => {
                (*self.variables.get(&param.into()).unwrap()).into()
            }
            Place::ProcParam { name, param } => todo!(),
            Place::FuncParam { name, param } => todo!(),
            Place::Ref { ref_var, pointer_type } => {
                self.compile_place(Typed { node: &ref_var, r#type: *pointer_type })
            }
            Place::File { var, component_type } => todo!(),
            Place::Indexed { array_var, index, array_type } => {
                let array_ptr = self.compile_place(array_var.as_deref());
                let &TypeKind::Array { index: idx, .. } = self.ty_ctx.get_type(*array_type) else {
                    unreachable!()
                };
                let index = self.compile_expr(index.as_deref());
                let array_type = self.get_or_intern_type(array_var.r#type);
                unsafe {
                    self.builder.build_gep(
                        array_type,
                        array_ptr.into_pointer_value(),
                        &[self.zero, index.into_int_value()],
                        "array-index",
                    )
                }
                .unwrap()
                .into()
            }
            Place::Field { record_var, field_name, field } => {
                let record_ptr = self.compile_place(record_var.as_deref());
                let TypeKind::Record { fixed, .. } = self.ty_ctx.get_type(record_var.r#type) else {
                    unreachable!()
                };
                let index = fixed.iter().position(|f| f == field).unwrap();
                let struct_type = self.get_or_intern_type(record_var.r#type);
                self.builder
                    .build_struct_gep(
                        struct_type,
                        record_ptr.into_pointer_value(),
                        index as u32,
                        "field-access",
                    )
                    .unwrap()
                    .into()
            }
            Place::WithFieldAlias { name, record_var, field } => todo!(),
        }
    }

    fn compile_writeln_call(&mut self, file_var: Typed<&Place>, write_params: &[WriteParam]) {
        let stdout = self
            .builder
            .build_load(self.ptr_type, self.stdout.as_pointer_value(), "load-stdout")
            .unwrap()
            .into();

        let args = write_params
            .iter()
            .map(|wp| (wp.param.r#type, self.compile_expr(wp.param.as_ref()), wp.specs.as_ref()))
            .collect::<Vec<_>>();

        for (r#type, arg, spec) in args {
            match self.ty_ctx.get_type(r#type) {
                TypeKind::Integer => self
                    .builder
                    .build_call(self.write_int, &[stdout, arg.into()], "write-int")
                    .unwrap(),
                TypeKind::Real => self
                    .builder
                    .build_call(self.write_real, &[stdout, arg.into()], "write-real")
                    .unwrap(),
                TypeKind::Boolean => self
                    .builder
                    .build_call(self.write_bool, &[stdout, arg.into()], "write-bool")
                    .unwrap(),
                TypeKind::Char => self
                    .builder
                    .build_call(self.write_char, &[stdout, arg.into()], "write-char")
                    .unwrap(),
                TypeKind::Array { packed: true, index, elem }
                    if let TypeKind::Subrange { lower: 1, upper, .. } =
                        self.ty_ctx.get_type((*index).into()) =>
                {
                    let string_length = self.ptr_size_type.const_int(*upper as u64, false);
                    self.builder
                        .build_call(
                            self.write_string,
                            &[stdout, arg.into(), string_length.into()],
                            "write-string",
                        )
                        .unwrap()
                }
                _ => unreachable!(),
            };
        }
        self.builder.build_call(self.write_newline, &[stdout.into()], "write-newline").unwrap();
    }

    fn compile_expr(&mut self, expr: Typed<&Expr>) -> BasicValueEnum<'ctx> {
        match expr.node {
            Expr::Nil => self.ptr_type.const_null().into(),
            Expr::True => todo!(),
            Expr::False => todo!(),
            &Expr::IntLit(num) => {
                self.context.i64_type().const_int(num.cast_unsigned(), false).into()
            }
            Expr::RealLit(num) => self.context.f64_type().const_float(*num).into(),
            Expr::CharLit(c) => self.context.i8_type().const_int(*c as u64, false).into(),
            Expr::StrLit(string) => self.strings.get(string).unwrap().as_pointer_value().into(),
            Expr::Place(place) => {
                let ty = self.get_or_intern_type(expr.r#type);
                let place = self
                    .compile_place(Typed { node: place, r#type: expr.r#type })
                    .into_pointer_value();
                self.builder.build_load(ty, place, "load-var").unwrap()
            }
            Expr::Enum(_, def) => todo!(),
            Expr::IntToReal(num) => {
                let num = self.compile_expr(num.as_ref().as_ref()).into_int_value();
                self.builder
                    .build_signed_int_to_float(num, self.context.f64_type(), "int-to-real")
                    .unwrap()
                    .into()
            }
            Expr::Set(members) => todo!(),
            Expr::FuncCall { name, def, args } => {
                let func = self.module.get_function(self.rodeo.resolve(&name)).unwrap();
                self.compile_call(func, args).unwrap()
            }
            Expr::UnaryOp { op, operand } => todo!(),
            Expr::BinOp { op, left, right } => {
                self.compile_binop(*op, left.as_ref().as_ref(), right.as_ref().as_ref())
            }
        }
    }

    fn compile_call(
        &mut self,
        routine: FunctionValue<'ctx>,
        args: &[(ParamId, Arg)],
    ) -> Option<BasicValueEnum<'ctx>> {
        let args = args
            .into_iter()
            .map(|(_, arg)| {
                match arg {
                    Arg::Value(arg) => match self.ty_ctx.get_type(arg.r#type) {
                        TypeKind::Array { .. } | TypeKind::Record { .. } => {
                            let Expr::Place(place) = &arg.node else {
                                unreachable!(
                                    "pretty sure arrays and records solely arise from Expr::Place"
                                )
                            };
                            // Bypass the `build_load` that `compile_expr` inserts
                            self.compile_place(Typed { node: place, r#type: arg.r#type }).into()
                        }
                        _ => self.compile_expr(arg.as_ref()).into(),
                    },
                    Arg::Var(arg) => self.compile_place(arg.as_ref()).into(),
                    Arg::Proc(name, _) | Arg::Func(name, _) => self
                        .module
                        .get_function(self.rodeo.resolve(name))
                        .unwrap()
                        .as_global_value()
                        .as_pointer_value()
                        .into(),
                }
            })
            .collect::<Vec<_>>();

        self.builder.build_call(routine, &args, "func-call").unwrap().try_as_basic_value().basic()
    }

    fn compile_binop(
        &mut self,
        op: BinOp,
        left: Typed<&Expr>,
        right: Typed<&Expr>,
    ) -> BasicValueEnum<'ctx> {
        let left_value = self.compile_expr(left);
        let right_value = self.compile_expr(right);

        macro_rules! arith {
            ($self:ident, $builder:ident, $left:ident, $right:ident, $conv:ident, $name:literal) => {
                $self.builder.$builder($left.$conv(), $right.$conv(), $name).unwrap().into()
            };
        }

        // canadian mounted police
        macro_rules! cmp {
            ($self:ident, $kind:ident, $pred:path, $left:ident, $right:ident, $name:expr) => {
                paste! {
                    $self
                        .builder
                        .[<build_ $kind _compare>](
                            $pred,
                            left_value.[<into_ $kind _value>](),
                            right_value.[<into_ $kind _value>](),
                            $name,
                        )
                        .unwrap()
                        .into()
                }
            };
        }

        use inkwell::FloatPredicate as F;
        use inkwell::IntPredicate as I;

        // Had to stick it in a statement because attributes on expressions are experimental 🙄
        #[rustfmt::skip]
        let res = match op {
            BinOp::IAdd => arith!(self, build_int_add, left_value, right_value, into_int_value, "temp-iadd"),
            BinOp::ISub => arith!(self, build_int_sub, left_value, right_value, into_int_value, "temp-isub"),
            BinOp::IMul => arith!(self, build_int_mul, left_value, right_value, into_int_value, "temp-imul"),
            BinOp::IDiv => arith!(self, build_int_signed_div, left_value, right_value, into_int_value, "temp-idiv"),
            BinOp::IMod => arith!(self, build_int_signed_rem, left_value, right_value, into_int_value, "temp-imod"),
            BinOp::Union => todo!(),
            BinOp::Diff => todo!(),
            BinOp::Inter => todo!(),
            BinOp::RAdd => arith!(self, build_float_add, left_value, right_value, into_float_value, "temp-fadd"),
            BinOp::RSub => arith!(self, build_float_sub, left_value, right_value, into_float_value, "temp-fsub"),
            BinOp::RMul => arith!(self, build_float_mul, left_value, right_value, into_float_value, "temp-fmul"),
            BinOp::RQuot => arith!(self, build_float_div, left_value, right_value, into_float_value, "temp-fdiv"),
            BinOp::BAnd => arith!(self, build_and, left_value, right_value, into_int_value, "temp-and"),
            BinOp::BOr => arith!(self, build_or, left_value, right_value, into_int_value, "temp-or"),
            BinOp::IEq => cmp!(self, int, I::EQ, left_value, right_value, "temp-ieq"),
            BinOp::INEq => cmp!(self, int, I::NE, left_value, right_value, "temp-ineq"),
            BinOp::ILT => cmp!(self, int, I::SLT, left_value, right_value, "temp-ilt"),
            BinOp::IGT => cmp!(self, int, I::SGT, left_value, right_value, "temp-igt"),
            BinOp::ILEq => cmp!(self, int, I::SLE, left_value, right_value, "temp-ileq"),
            BinOp::IGEq => cmp!(self, int, I::SGE, left_value, right_value, "temp-igeq"),
            BinOp::REq => cmp!(self, float, F::OEQ, left_value, right_value, "temp-req"),
            BinOp::RNEq => cmp!(self, float, F::ONE, left_value, right_value, "temp-rneq"),
            BinOp::RLT => cmp!(self, float, F::OLT, left_value, right_value, "temp-rlt"),
            BinOp::RGT => cmp!(self, float, F::OGT, left_value, right_value, "temp-rgt"),
            BinOp::RLEq => cmp!(self, float, F::OLE, left_value, right_value, "temp-rleq"),
            BinOp::RGEq => cmp!(self, float, F::OGE, left_value, right_value, "temp-rgeq"),
            // These could've been combined but I wanted accurate SSA var names without allocating
            BinOp::BEq => cmp!(self, int, I::EQ, left_value, right_value, "temp-beq"),
            BinOp::BNEq => cmp!(self, int, I::NE, left_value, right_value, "temp-bneq"),
            BinOp::BLT => cmp!(self, int, I::ULT, left_value, right_value, "temp-blt"),
            BinOp::BGT => cmp!(self, int, I::UGT, left_value, right_value, "temp-bgt"),
            BinOp::BLEq => cmp!(self, int, I::ULE, left_value, right_value, "temp-bleq"),
            BinOp::BGEq => cmp!(self, int, I::UGE, left_value, right_value, "temp-bgeq"),
            BinOp::CEq => cmp!(self, int, I::EQ, left_value, right_value, "temp-ceq"),
            BinOp::CNEq => cmp!(self, int, I::EQ, left_value, right_value, "temp-ceq"),
            BinOp::CLT => cmp!(self, int, I::ULT, left_value, right_value, "temp-clt"),
            BinOp::CGT => cmp!(self, int, I::UGT, left_value, right_value, "temp-cgt"),
            BinOp::CLEq => cmp!(self, int, I::ULE, left_value, right_value, "temp-cleq"),
            BinOp::CGEq => cmp!(self, int, I::UGE, left_value, right_value, "temp-cgeq"),
            BinOp::EEq => cmp!(self, int, I::EQ, left_value, right_value, "temp-eeq"),
            BinOp::ENEq => cmp!(self, int, I::NE, left_value, right_value, "temp-eneq"),
            BinOp::ELT => cmp!(self, int, I::ULT, left_value, right_value, "temp-elt"),
            BinOp::EGT => cmp!(self, int, I::UGT, left_value, right_value, "temp-egt"),
            BinOp::ELEq => cmp!(self, int, I::ULE, left_value, right_value, "temp-eleq"),
            BinOp::EGEq => cmp!(self, int, I::UGE, left_value, right_value, "temp-egeq"),
            BinOp::SubEq => todo!(),
            BinOp::SubNEq => todo!(),
            BinOp::SubLT => todo!(),
            BinOp::SubGT => todo!(),
            BinOp::SubLEq => todo!(),
            BinOp::SubGEq => todo!(),
            BinOp::PtrEq => cmp!(self, int, I::EQ, left_value, right_value, "temp-ptreq"),
            BinOp::PtrNEq => cmp!(self, int, I::NE, left_value, right_value, "temp-ptrneq"),
            BinOp::StrEq => todo!(), // We'll need memcmp for this one
            BinOp::StrNEq => todo!(),
            BinOp::StrLT => todo!(),
            BinOp::StrGT => todo!(),
            BinOp::StrLEq => todo!(),
            BinOp::StrGEq => todo!(),
            BinOp::SetEq => todo!(),
            BinOp::SetNEq => todo!(),
            BinOp::SetLEq => todo!(),
            BinOp::SetGEq => todo!(),
            BinOp::SetIn => todo!(),
        };
        res
    }

    fn get_or_intern_type(&mut self, r#type: TypeId) -> BasicTypeEnum<'ctx> {
        if let Some(&r#type) = self.types.get(&r#type) {
            r#type
        } else {
            let type_res = self.convert_type(r#type);
            self.types.insert(r#type, type_res);
            type_res
        }
    }

    fn convert_type(&mut self, r#type: TypeId) -> BasicTypeEnum<'ctx> {
        match self.ty_ctx.get_type(r#type) {
            // TODO: Check how many members there are and adjust the integer width appropriately
            TypeKind::Enumerated { members } => self.context.i64_type().into(),
            TypeKind::Subrange { host_type, lower, upper } => self.context.i64_type().into(),
            TypeKind::Integer => self.context.i64_type().into(),
            TypeKind::Real => self.context.f64_type().into(),
            TypeKind::Boolean => self.context.bool_type().into(),
            TypeKind::Char => self.context.i8_type().into(),
            // We'll just pretend `File of T` -> `FILE *` for now
            TypeKind::File(_) | TypeKind::Text => self.ptr_type.into(),
            &TypeKind::Array { packed: true, index, elem }
                if let TypeKind::Subrange { lower: 1, .. } = self.ty_ctx.get_type(index.into())
                    && elem == TypeId::from(self.ty_ctx.char) =>
            {
                self.ptr_type.into()
            }
            TypeKind::Array { packed: _, index, elem } => {
                let size = match self.ty_ctx.get_type((*index).into()) {
                    TypeKind::Enumerated { members } => members.len() as u32,
                    TypeKind::Subrange { host_type, lower, upper } => (*upper - *lower) as u32,
                    TypeKind::Integer => u32::MAX,
                    TypeKind::Boolean => 2,
                    TypeKind::Char => u8::MAX as u32 + 1,
                    _ => unreachable!(),
                };
                self.get_or_intern_type(*elem).array_type(size).into()
            }
            TypeKind::Record { packed, fixed, variant } => {
                let fields = fixed
                    .iter()
                    .map(|f| {
                        let DefPoint::UserDef { kind: DefKind::Field { r#type, .. }, .. } =
                            self.ty_ctx.get_def((*f).into())
                        else {
                            unreachable!()
                        };
                        self.get_or_intern_type(*r#type)
                    })
                    .collect::<Vec<_>>();
                self.context.struct_type(&fields, false).into()
            }
            TypeKind::Set { packed, member_ty } => todo!(),
            TypeKind::Pointer(type_id) => todo!(),
            TypeKind::PointerOfT => todo!(),
            TypeKind::SetOfT => todo!(),
        }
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

    fn init_strings(&mut self) {
        let mut strings = self
            .ty_ctx
            .iter_strings()
            .map(|(id, string)| {
                let name = &id.to_string();
                let global = self.builder.build_global_string_ptr(string, name).unwrap();
                (id, global)
            })
            .collect::<HashMap<_, _>>();
        std::mem::swap(&mut self.strings, &mut strings);
    }

    pub fn dump_module(&self) {
        println!("\nLLVM IR:\n{}", self.module.print_to_string().to_string());
        self.module.verify().unwrap();
    }

    pub fn dump_assembly(&self) {
        let buf = self
            .machine
            .write_to_memory_buffer(&self.module, FileType::Assembly)
            .expect("Failed to write asm");

        println!("\nAsm Repr:\n{}", str::from_utf8(buf.as_slice()).unwrap());
    }

    /* I refuse to let LLVM touch the filesystem, feels like that should be the concern of this driver code */

    pub fn write_llir_module(&self, output_path: impl AsRef<Path>) -> io::Result<()> {
        let llir = self.module.print_to_string();
        let llir = llir.to_str().unwrap();
        fs::write(output_path, llir)
    }

    pub fn write_obj_file(&self, output_path: impl AsRef<Path>) -> io::Result<()> {
        let buffer = self
            .machine
            .write_to_memory_buffer(&self.module, FileType::Object)
            .expect("Failed to generate object file");
        fs::write(output_path, buffer.as_slice())
    }
}
