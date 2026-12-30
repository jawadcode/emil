use std::fmt::{self, Display, Pointer, Write};

use lasso::Rodeo;

use colored::Colorize;

use crate::{
    ast::UnspanIdent,
    sema::{
        Analyser,
        context::{
            Constant, DefId, DefKind, DefPoint, ParamId, ParamKind, ParamType, TypeId, TypeKind,
            TypingContext, WithRecordVarId,
        },
    },
    tast::{
        Typed,
        expr::{Arg, Expr, Place, SetMember},
        program::{Block, ConstDef, FuncSig, ProcSig, Program, RoutineDecl, TypeDef, VarDecl},
        stmt::{Case, MaybeLabelledStmt, Stmt, WriteParam, WriteParamSpecs},
    },
    utils::{
        DisplayConj,
        pretty_print::{Pretties, PrettiesCopy, PrettyDisplay, fmt_pretty_sep},
    },
};

#[derive(Clone, Copy)]
pub struct ProgCtx<'ctx, 'lso> {
    pub ty_ctx: &'ctx TypingContext,
    pub rodeo: &'lso Rodeo,
}

const INDENT: &str = "    ";

impl<'ctx, 'lso> PrettyDisplay<ProgCtx<'ctx, 'lso>> for Program {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        let Program { name, params, block } = self;
        write!(f, "{} {}(", "program".purple(), ctx.rodeo.resolve(name).yellow())?;
        fmt_defs(params, ", ", ctx, state, f)?;
        write!(f, ")")?;
        block.fmt_with_ctx(ctx, state + 1, f)
    }
}

impl<'ctx, 'lso> PrettyDisplay<ProgCtx<'ctx, 'lso>> for Block {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        let Block { label_decls, const_defs, type_defs, var_decls, routine_decls, stmts } = self;
        let indent = INDENT.repeat(state);
        write!(
            f,
            "\n{indent}{} {}\n{indent}{}",
            "label".purple(),
            DisplayConj(label_decls),
            "const".purple()
        )?;

        for const_def in const_defs {
            let ConstDef { name, def: _, value, r#type } = const_def;
            write!(f, "\n{indent}{INDENT}{} : ", ctx.rodeo.resolve(name).blue())?;
            (*r#type).fmt_with_ctx(ctx, state, f)?;
            f.write_str(" = ")?;
            value.fmt_with_ctx(ctx, state, f)?;
        }

        write!(f, "\n{indent}{}", "type".purple())?;
        for type_def in type_defs {
            let TypeDef { name, def } = type_def;
            write!(f, "\n{indent}{INDENT}{} = ", ctx.rodeo.resolve(name).blue())?;
            FullType(*def).fmt_with_ctx(ctx, state, f)?;
        }

        write!(f, "\n{indent}{}", "var".purple())?;
        for var_decl in var_decls {
            let VarDecl { name, def: _, r#type } = var_decl;
            write!(f, "\n{indent}{INDENT}{} : ", ctx.rodeo.resolve(name).blue())?;
            r#type.fmt_with_ctx(ctx, state, f)?;
        }

        for routine_decl in routine_decls {
            write!(f, "\n\n{indent}")?;
            match routine_decl {
                RoutineDecl::ProcFwd(ProcSig { name, def: _, params }) => {
                    write!(f, "{} {}(", "procedure".purple(), ctx.rodeo.resolve(name).blue())?;
                    fmt_defs(params, "; ", ctx, state, f)?;
                    f.write_str(") ")?;
                    write!(f, "{}", "forward".dimmed().italic())?;
                }
                RoutineDecl::ProcImpl { name, def: _, body } => {
                    write!(f, "{} {}", "procedure".purple(), ctx.rodeo.resolve(name).blue())?;
                    body.fmt_with_ctx(ctx, state + 1, f)?;
                }
                RoutineDecl::WholeProc { sig: ProcSig { name, def: _, params }, body } => {
                    write!(f, "{} {}(", "procedure".purple(), ctx.rodeo.resolve(name).blue())?;
                    fmt_defs(params, "; ", ctx, state, f)?;
                    f.write_str(")")?;
                    body.fmt_with_ctx(ctx, state + 1, f)?;
                }
                RoutineDecl::FuncFwd(FuncSig { name, def: _, params, result }) => {
                    write!(f, "{} {}(", "function".purple(), ctx.rodeo.resolve(name).blue())?;
                    fmt_defs(params, "; ", ctx, state, f)?;
                    f.write_str(") : ")?;
                    result.fmt_with_ctx(ctx, state, f)?;
                    f.write_str(" ")?;
                    write!(f, "{}", "forward".dimmed().italic())?;
                }
                RoutineDecl::FuncImpl { name, def: _, body } => {
                    write!(f, "{} {}", "function".purple(), ctx.rodeo.resolve(name).blue())?;
                    body.fmt_with_ctx(ctx, state + 1, f)?;
                }
                RoutineDecl::WholeFunc { sig: FuncSig { name, def: _, params, result }, body } => {
                    write!(f, "{} {}(", "function".purple(), ctx.rodeo.resolve(name).blue())?;
                    fmt_defs(params, "; ", ctx, state, f)?;
                    f.write_str(") : ")?;
                    result.fmt_with_ctx(ctx, state, f)?;
                    body.fmt_with_ctx(ctx, state + 1, f)?;
                }
            }
        }

        writeln!(f)?;
        for stmt in stmts {
            stmt.fmt_with_ctx(ctx, state, f)?;
        }

        Ok(())
    }
}

impl<'ctx, 'lso> PrettyDisplay<ProgCtx<'ctx, 'lso>> for MaybeLabelledStmt {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        let MaybeLabelledStmt { label, stmt } = self;
        let indent = INDENT.repeat(state);
        match stmt {
            Stmt::Compound(_) => {}
            _ => write!(f, "\n{indent}")?,
        }
        if let Some(label) = label {
            write!(f, "{}: ", label.to_string().bright_green())?;
        }
        match stmt {
            Stmt::Empty => write!(f, "{}", "<empty>".dimmed().italic()),
            Stmt::Assign { var, value } => {
                var.fmt_with_ctx(ctx, state, f)?;
                f.write_str(" := ")?;
                value.fmt_with_ctx(ctx, state, f)
            }
            Stmt::SetReturn(value) => {
                write!(f, "{} ", "return".purple())?;
                value.fmt_with_ctx(ctx, state, f)
            }
            Stmt::ReadCall(places) => todo!(),
            Stmt::ReadlnCall(places) => todo!(),
            Stmt::WriteCall(write_params) => todo!(),
            Stmt::WritelnCall(file_var, write_params) => {
                write!(f, "{}(", "writeln".blue())?;
                file_var.fmt_with_ctx(ctx, state, f)?;
                f.write_char(';')?; // To separate file variable from write-params
                if !write_params.is_empty() {
                    f.write_char(' ')?;
                }
                fmt_pretty_sep::<_, _, ','>(ctx, state, write_params, f)?;
                f.write_char(')')
            }
            Stmt::ProcCall { name, def, args } => {
                DefId::from(*def).fmt_with_ctx(ctx, state, f)?;
                f.write_char('(')?;
                fmt_pretty_sep::<_, _, ','>(ctx, state, args, f)?;
                f.write_char(')')
            }
            Stmt::Goto(label) => {
                write!(f, "{} {}", "goto".purple(), label.to_string().bright_green())
            }
            Stmt::Compound(maybe_labelled_stmts) => {
                Pretties::new(maybe_labelled_stmts.iter(), "").fmt_with_ctx(ctx, state, f)
            }
            Stmt::If { cond, then, r#else } => {
                "if ".purple().fmt(f)?;
                cond.fmt_with_ctx(ctx, state, f)?;
                write!(f, "\n{indent}{INDENT}{} ", "then".purple())?;
                if let Some(r#else) = r#else {
                    write!(f, "\n{indent}{INDENT}{} ", "else".purple())?;
                    r#else.fmt(f)
                } else {
                    Ok(())
                }
            }
            Stmt::Case { index, cases } => {
                "case ".purple().fmt(f)?;
                index.fmt_with_ctx(ctx, state, f)?;
                " of".purple().fmt(f)?;
                Pretties::new(cases.iter(), ";").fmt_with_ctx(ctx, state + 1, f)
            }
            Stmt::While { cond, body } => {
                "while ".purple().fmt(f)?;
                cond.fmt_with_ctx(ctx, state, f)?;
                " do".purple().fmt(f)?;
                body.as_ref().fmt_with_ctx(ctx, state + 1, f)
            }
            Stmt::Repeat { body, cond } => {
                "repeat".purple().fmt(f)?;
                Pretties::new(body.iter(), "\n").fmt_with_ctx(ctx, state + 1, f)?;
                write!(f, "\n{indent}{} ", "until".purple())?;
                cond.fmt_with_ctx(ctx, state, f)
            }
            Stmt::For { control_var, control_var_def, from, direction, to, body } => {
                "for ".purple().fmt(f)?;
                let (control_var_ty, control_var) = control_var;
                write!(f, "{} : ", ctx.rodeo.resolve(control_var).blue())?;
                TypeId::from(*control_var_ty).fmt_with_ctx(ctx, state, f)?;
                f.write_str(" := ")?;
                from.fmt_with_ctx(ctx, state, f)?;
                write!(f, " {} ", <&'static str>::from(direction).purple())?;
                to.fmt_with_ctx(ctx, state, f)?;
                body.as_ref().fmt_with_ctx(ctx, state + 1, f)
            }
            Stmt::With { vars, body } => {
                "with ".purple().fmt(f)?;
                Pretties::new(vars.iter(), ", ").fmt_with_ctx(ctx, state, f)?;
                " do ".purple().fmt(f)?;
                body.fmt_with_ctx(ctx, state + 1, f)
            }
        }
    }
}

impl<'ctx, 'lso> PrettyDisplay<ProgCtx<'ctx, 'lso>> for (Typed<Place>, WithRecordVarId) {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        let (expr, def) = self;
        def.fmt(f)?;
        f.write_str(": ")?;
        expr.fmt_with_ctx(ctx, state, f)
    }
}

impl<'ctx, 'lso> PrettyDisplay<ProgCtx<'ctx, 'lso>> for Case {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        let indent = INDENT.repeat(state);
        write!(f, "\n{indent}")?;
        let Case { labels, body } = self;
        Pretties::new(labels.iter(), ", ").fmt_with_ctx(ctx, state, f)?;
        " do".purple().fmt(f)?;
        body.fmt_with_ctx(ctx, state + 1, f)
    }
}

impl<'ctx, 'lso> PrettyDisplay<ProgCtx<'ctx, 'lso>> for (TypeId, Constant) {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        let (r#type, r#const) = self;
        r#const.fmt_with_ctx(ctx, state, f)?;
        f.write_str(" : ")?;
        r#type.fmt_with_ctx(ctx, state, f)
    }
}

impl<'ctx, 'lso> PrettyDisplay<ProgCtx<'ctx, 'lso>> for WriteParam {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        let WriteParam { param, specs } = self;
        param.fmt_with_ctx(ctx, state, f)?;
        if let Some(WriteParamSpecs { field_width, frac_digits }) = specs {
            f.write_char(':')?;
            field_width.fmt_with_ctx(ctx, state, f)?;
            if let Some(frac_digits) = frac_digits {
                frac_digits.fmt_with_ctx(ctx, state, f)?;
            }
        }
        Ok(())
    }
}

impl<'ctx, 'lso> PrettyDisplay<ProgCtx<'ctx, 'lso>> for Expr {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        match self {
            Expr::Nil => write!(f, "{}", "nil".bright_green()),
            Expr::True => write!(f, "{}", "true".bright_green()),
            Expr::False => write!(f, "{}", "false".bright_green()),
            Expr::IntLit(n) => write!(f, "{}", n.to_string().bright_green()),
            Expr::RealLit(n) => write!(f, "{}", n.to_string().bright_green()),
            Expr::CharLit(c) => write!(f, "'{}'", char::from(*c).to_string().yellow()),
            Expr::StrLit(string_id) => {
                write!(f, "\"{}\"", ctx.ty_ctx.get_string(*string_id).yellow())
            }
            Expr::Place(place) => place.fmt_with_ctx(ctx, state, f),
            Expr::Enum(_, r#enum) => DefId::from(*r#enum).fmt_with_ctx(ctx, state, f),
            Expr::IntToReal(expr) => {
                f.write_char('(')?;
                write!(f, "{} ", "coerce".dimmed().italic())?;
                expr.fmt_with_ctx(ctx, state, f)?;
                f.write_char(')')
            }
            Expr::Set(members) => {
                f.write_char('[')?;
                fmt_pretty_sep::<_, _, ','>(ctx, state, members, f)?;
                f.write_char(']')
            }
            Expr::FuncCall { name, def, args } => {
                DefId::from(*def).fmt_with_ctx(ctx, state, f)?;
                f.write_char('(')?;
                fmt_pretty_sep::<_, _, ','>(ctx, state, args, f)?;
                f.write_char(')')
            }
            Expr::UnaryOp { op, operand } => {
                f.write_str(op.into())?;
                operand.fmt_with_ctx(ctx, state, f)
            }
            Expr::BinOp { op, left, right } => {
                f.write_char('(')?;
                left.fmt_with_ctx(ctx, state, f)?;
                f.write_char(')')?;
                f.write_char(' ')?;
                "<".dimmed().fmt(f)?;
                <&'static str>::from(op).dimmed().fmt(f)?;
                ">".dimmed().fmt(f)?;
                f.write_char(' ')?;
                f.write_char('(')?;
                right.fmt_with_ctx(ctx, state, f)?;
                f.write_char(')')
            }
        }
    }
}

impl<'ctx, 'lso> PrettyDisplay<ProgCtx<'ctx, 'lso>> for (ParamId, Arg) {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        let (param, arg) = self;
        DefId::from(*param).fmt_with_ctx(ctx, state, f)?;
        f.write_str(" = ")?;
        match arg {
            Arg::Value(arg) => arg.fmt_with_ctx(ctx, state, f),
            Arg::Var(arg) => arg.fmt_with_ctx(ctx, state, f),
            Arg::Proc(_, proc) => DefId::from(*proc).fmt_with_ctx(ctx, state, f),
            Arg::Func(_, func) => DefId::from(*func).fmt_with_ctx(ctx, state, f),
        }
    }
}

impl<'ctx, 'lso> PrettyDisplay<ProgCtx<'ctx, 'lso>> for SetMember {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        match self {
            SetMember::One(typed) => typed.fmt_with_ctx(ctx, state, f),
            SetMember::Range { start, end } => {
                start.fmt_with_ctx(ctx, state, f)?;
                f.write_str("..")?;
                end.fmt_with_ctx(ctx, state, f)
            }
        }
    }
}

impl<'ctx, 'lso, T> PrettyDisplay<ProgCtx<'ctx, 'lso>> for Typed<T>
where
    T: std::fmt::Debug + Clone + PrettyDisplay<ProgCtx<'ctx, 'lso>, S = usize>,
{
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        self.node.fmt_with_ctx(ctx, state, f)?;
        f.write_str(" : ")?;
        self.r#type.fmt_with_ctx(ctx, state, f)
    }
}

impl<'ctx, 'lso> PrettyDisplay<ProgCtx<'ctx, 'lso>> for Place {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        match self {
            Place::BuiltinVar(builtin_var) => {
                write!(f, "{}", <&'static str>::from(builtin_var).dimmed())
            }
            Place::Plain { name, def } => name.fmt_with_ctx(ctx, state, f),
            Place::ValueParam { name, param } => {
                f.write_char('(')?;
                write!(f, "{}", ctx.rodeo.resolve(name))?;
                write!(f, " {} ", "from".italic().dimmed())?;
                let DefPoint::UserDef { kind: DefKind::Param { routine, .. }, .. } =
                    ctx.ty_ctx.get_def((*param).into())
                else {
                    unreachable!()
                };
                routine.fmt_with_ctx(ctx, state, f)?;
                f.write_char(')')
            }
            Place::VarParam { name, param } => {
                f.write_char('(')?;
                write!(f, "{} ", "var".purple())?;
                write!(f, "{}", ctx.rodeo.resolve(name))?;
                write!(f, " {} ", "from".italic().dimmed())?;
                DefId::from(*param).fmt_with_ctx(ctx, state, f)?;
                f.write_char(')')
            }
            Place::ProcParam { name, .. } => {
                "procedure ".purple().fmt(f)?;
                write!(f, "{}", ctx.rodeo.resolve(name).blue())
            }
            Place::FuncParam { name, .. } => {
                "function ".purple().fmt(f)?;
                write!(f, "{}", ctx.rodeo.resolve(name).blue())
            }
            Place::Ref { ref_var, pointer_type } => {
                f.write_char('(')?;
                ref_var.fmt_with_ctx(ctx, state, f)?;
                f.write_char('^')?;
                f.write_str(" : ")?;
                pointer_type.fmt_with_ctx(ctx, state, f)?;
                f.write_char(')')
            }
            Place::File { var, component_type } => {
                f.write_char('(')?;
                var.fmt_with_ctx(ctx, state, f)?;
                f.write_str(" F^")?;
                f.write_str(" : ")?;
                component_type.fmt_with_ctx(ctx, state, f)?;
                f.write_char(')')
            }
            Place::Indexed { array_var, index, array_type } => {
                f.write_char('(')?;
                array_var.node.fmt_with_ctx(ctx, state, f)?;
                f.write_str(" : ")?;
                array_var.r#type.fmt_with_ctx(ctx, state, f)?;
                f.write_char('[')?;
                index.node.fmt_with_ctx(ctx, state, f)?;
                f.write_str(" : ")?;
                index.r#type.fmt_with_ctx(ctx, state, f)?;
                f.write_char(']')?;
                f.write_str(" : ")?;
                let TypeKind::Array { elem, .. } = ctx.ty_ctx.get_type(array_var.r#type) else {
                    unreachable!()
                };
                elem.fmt_with_ctx(ctx, state, f)?;
                f.write_char(')')
            }
            Place::Field { record_var, field_name, field } => {
                f.write_str("((")?;
                record_var.node.fmt_with_ctx(ctx, state, f)?;
                f.write_str(" : ")?;
                record_var.r#type.fmt_with_ctx(ctx, state, f)?;
                f.write_char(')')?;
                f.write_char('.')?;
                write!(f, "{}", ctx.rodeo.resolve(field_name).blue())?;
                let DefPoint::UserDef { kind: DefKind::Field { r#type, .. }, .. } =
                    ctx.ty_ctx.get_def((*field).into())
                else {
                    unreachable!()
                };
                f.write_str(" : ")?;
                r#type.fmt_with_ctx(ctx, state, f)?;
                f.write_char(')')
            }
            Place::WithFieldAlias { name, record_var, field } => {
                record_var.fmt(f)?;
                write!(f, ".{}", ctx.rodeo.resolve(name).blue())
            }
        }
    }
}

impl<'ctx, 'lso> PrettyDisplay<ProgCtx<'ctx, 'lso>> for Constant {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        match self {
            Constant::Int(n) => write!(f, "{}", n.to_string().bright_green()),
            Constant::Real(n) => write!(f, "{}", n.to_string().bright_green()),
            Constant::Bool(b) => {
                write!(f, "{}", if *b { "true" } else { "false" }.bright_green())
            }
            Constant::Char(c) => write!(f, "'{}'", char::from(*c).to_string().dimmed()),
            Constant::Str(string_id) => {
                write!(f, "\"{}\"", ctx.ty_ctx.get_string(*string_id).yellow())
            }
            Constant::Enum { r#enum, member_idx } => {
                let TypeKind::Enumerated { members } = ctx.ty_ctx.get_type(*r#enum) else {
                    unreachable!()
                };
                DefId::from(members[*member_idx as usize]).fmt_with_ctx(ctx, state, f)
            }
        }
    }
}

pub struct FullType<T>(T);

impl<'ctx, 'lso> PrettyDisplay<ProgCtx<'ctx, 'lso>> for FullType<TypeId> {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        let &FullType(r#type) = self;
        match ctx.ty_ctx.get_type(r#type) {
            TypeKind::Enumerated { members } => {
                f.write_char('(')?;
                fmt_defs(members, ", ", ctx, state, f)?;
                f.write_char(')')
            }
            TypeKind::Subrange { host_type, lower, upper } => {
                write!(
                    f,
                    "{}..{} : ",
                    lower.to_string().bright_green(),
                    upper.to_string().bright_green()
                )?;
                TypeId::from(*host_type).fmt_with_ctx(ctx, state, f)
            }
            TypeKind::Integer => write!(f, "{}", "Integer".purple()),
            TypeKind::Real => write!(f, "{}", "Real".purple()),
            TypeKind::Boolean => write!(f, "{}", "Boolean".purple()),
            TypeKind::Char => write!(f, "{}", "Char".purple()),
            TypeKind::Text => "Text".purple().fmt(f),
            TypeKind::Array { packed, index, elem } => {
                if *packed {
                    "P".purple().fmt(f)?;
                }
                f.write_char('{')?;
                TypeId::from(*index).fmt_with_ctx(ctx, state, f)?;
                f.write_str(", ")?;
                elem.fmt_with_ctx(ctx, state, f)?;
                f.write_str("}")
            }
            TypeKind::Record { packed, fixed, variant } => {
                if *packed {
                    write!(f, "{} ", "Packed".purple())?;
                }
                write!(f, "{} ", "Record".purple())?;
                let fields = Analyser::get_fields(fixed, variant.as_ref()).map(|field| {
                    let DefPoint::UserDef { name, kind: DefKind::Field { r#type, .. }, .. } =
                        ctx.ty_ctx.get_def((*field).into())
                    else {
                        unreachable!()
                    };
                    (name, r#type)
                });

                for (field_name, field_type) in fields {
                    write!(f, "{} : ", ctx.rodeo.resolve(field_name).to_owned().blue())?;
                    field_type.fmt_with_ctx(ctx, state, f)?;
                    f.write_str("; ")?;
                }

                write!(f, "{}", "End".purple())
            }
            TypeKind::Set { packed, member_ty } => {
                if *packed {
                    f.write_str(&"P ".purple())?;
                }
                f.write_str("of ")?;
                TypeId::from(*member_ty).fmt_with_ctx(ctx, state, f)
            }
            TypeKind::File(component) => {
                write!(f, "{}", "F ".purple())?;
                f.write_str("of ")?;
                component.fmt_with_ctx(ctx, state, f)
            }
            TypeKind::Pointer(domain) => {
                write!(f, "{}", "P".purple())?;
                f.write_str(" of ")?;
                domain.fmt_with_ctx(ctx, state, f)
            }
            TypeKind::PointerOfT => unreachable!(),
            TypeKind::SetOfT => unreachable!(),
        }
    }
}

impl<'ctx, 'lso> PrettyDisplay<ProgCtx<'ctx, 'lso>> for TypeId {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        if let Some(name) = ctx.ty_ctx.get_type_name(*self) {
            ctx.rodeo.resolve(&name).cyan().fmt(f)
        } else {
            FullType(*self).fmt_with_ctx(ctx, state, f)
        }
    }
}

impl<'ctx, 'lso> PrettyDisplay<ProgCtx<'ctx, 'lso>> for DefId {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        match ctx.ty_ctx.get_def(*self) {
            DefPoint::BuiltinConst(bc) => bltn(bc, f),
            DefPoint::BuiltinType(bt) => bltn(bt, f),
            DefPoint::BuiltinVar(bv) => bltn(bv, f),
            DefPoint::BuiltinProc(bp) => bltn(bp, f),
            DefPoint::BuiltinFunc(bf) => bltn(bf, f),
            DefPoint::UserDef { name, kind, span: _ } => {
                let name = ctx.rodeo.resolve(name).blue();
                match kind {
                    DefKind::Param { kind, .. } => match kind {
                        ParamKind::Value(ParamType::TypeIdent(r#type)) => {
                            name.fmt(f)?;
                            f.write_str(" : ")?;
                            r#type.fmt_with_ctx(ctx, state, f)
                        }
                        ParamKind::Var(ParamType::TypeIdent(r#type)) => {
                            write!(f, "{} {name}", "var".purple())?;
                            f.write_str(" : ")?;
                            r#type.fmt_with_ctx(ctx, state, f)
                        }
                        ParamKind::Proc(_) => write!(f, "{} {name}", "procedure".purple()),
                        ParamKind::Func { .. } => write!(f, "{} {name}", "function".purple()),
                        _ => unreachable!(),
                    },
                    _ => name.fmt(f),
                }
            }
            DefPoint::WithRecordVar { r#type: _, span: _ } => {
                "<with-record-var>".dimmed().italic().fmt(f)
            }
        }
    }
}

impl<'ctx, 'lso> PrettyDisplay<ProgCtx<'ctx, 'lso>> for UnspanIdent {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        ctx.rodeo.resolve(self).blue().fmt(f)
    }
}

fn fmt_defs<T>(
    defs: &[T],
    sep: &'static str,
    ctx: &ProgCtx<'_, '_>,
    state: usize,
    f: &mut fmt::Formatter<'_>,
) -> fmt::Result
where
    T: Copy,
    DefId: From<T>,
{
    PrettiesCopy::new(defs.iter().cloned().map(DefId::from), sep).fmt_with_ctx(ctx, state, f)
}

fn bltn<T>(x: &T, f: &mut fmt::Formatter<'_>) -> fmt::Result
where
    T: Copy,
    &'static str: From<T>,
{
    <&'static str>::from(*x).dimmed().fmt(f)
}
