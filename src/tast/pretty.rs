use std::fmt::{self, Write};

use lasso::Rodeo;

use colored::{ColoredString, Colorize};

use crate::{
    sema::{
        Analyser,
        context::{Constant, DefId, DefKind, DefPoint, TypeId, TypeKind, TypingContext},
    },
    tast::program::{Block, ConstDef, FuncSig, ProcSig, Program, RoutineDecl, TypeDef, VarDecl},
    utils::{
        DisplayConj,
        pretty_print::{PrettyDisplay, fmt_pretty_sep},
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
        write!(f, "{} {}(", "program".purple(), ctx.rodeo.resolve(name).bright_green())?;
        fmt_pretty_sep::<_, _, ','>(ctx, state, params, f)?;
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
        let Block { label_decls, const_defs, type_defs, var_decls, routine_decls, stmts: _ } = self;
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
            write!(f, "\n{indent}{INDENT}{} : ", ctx.rodeo.resolve(name).bright_blue())?;
            (*r#type).fmt_with_ctx(ctx, state, f)?;
            f.write_str(" = ")?;
            value.fmt_with_ctx(ctx, state, f)?;
        }

        write!(f, "\n{indent}{}", "type".purple())?;
        for type_def in type_defs {
            let TypeDef { name, def } = type_def;
            write!(f, "\n{indent}{INDENT}{} = ", ctx.rodeo.resolve(name).bright_blue())?;
            def.fmt_with_ctx(ctx, state, f)?;
        }

        write!(f, "\n{indent}{}", "var".purple())?;
        for var_decl in var_decls {
            let VarDecl { name, def: _, r#type } = var_decl;
            write!(f, "\n{indent}{INDENT}{} : ", ctx.rodeo.resolve(name).bright_blue())?;
            r#type.fmt_with_ctx(ctx, state, f)?;
        }

        for routine_decl in routine_decls {
            write!(f, "\n\n{indent}")?;
            match routine_decl {
                RoutineDecl::ProcFwd(ProcSig { name, def: _, params }) => {
                    write!(
                        f,
                        "{} {}(",
                        "procedure".purple(),
                        ctx.rodeo.resolve(name).bright_blue()
                    )?;
                    fmt_pretty_sep::<_, _, ';'>(ctx, state, params, f)?;
                    f.write_str(") ")?;
                    write!(f, "{}", "forward".dimmed())?;
                }
                RoutineDecl::ProcImpl { name, def: _, body } => {
                    write!(
                        f,
                        "{} {}",
                        "procedure".purple(),
                        ctx.rodeo.resolve(name).bright_blue()
                    )?;
                    body.fmt_with_ctx(ctx, state + 1, f)?;
                }
                RoutineDecl::WholeProc { sig: ProcSig { name, def: _, params }, body } => {
                    write!(
                        f,
                        "{} {}(",
                        "procedure".purple(),
                        ctx.rodeo.resolve(name).bright_blue()
                    )?;
                    fmt_pretty_sep::<_, _, ';'>(ctx, state, params, f)?;
                    f.write_str(")")?;
                    body.fmt_with_ctx(ctx, state + 1, f)?;
                }
                RoutineDecl::FuncFwd(FuncSig { name, def: _, params, result }) => {
                    write!(
                        f,
                        "{} {}(",
                        "function".purple(),
                        ctx.rodeo.resolve(name).bright_blue()
                    )?;
                    fmt_pretty_sep::<_, _, ';'>(ctx, state, params, f)?;
                    f.write_str(") : ")?;
                    result.fmt_with_ctx(ctx, state, f)?;
                    f.write_str(" ")?;
                    write!(f, "{}", "forward".dimmed())?;
                }
                RoutineDecl::FuncImpl { name, def: _, body } => {
                    write!(f, "{} {}", "function".purple(), ctx.rodeo.resolve(name).bright_blue())?;
                    body.fmt_with_ctx(ctx, state + 1, f)?;
                }
                RoutineDecl::WholeFunc { sig: FuncSig { name, def: _, params, result }, body } => {
                    write!(
                        f,
                        "{} {}(",
                        "function".purple(),
                        ctx.rodeo.resolve(name).bright_blue()
                    )?;
                    fmt_pretty_sep::<_, _, ';'>(ctx, state, params, f)?;
                    f.write_str(") : ")?;
                    result.fmt_with_ctx(ctx, state, f)?;
                    body.fmt_with_ctx(ctx, state + 1, f)?;
                }
            }
        }

        Ok(())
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
                write!(f, "{}", if *b { "true".bright_blue() } else { "false".bright_blue() })
            }
            Constant::Char(c) => write!(f, "'{}'", char::from(*c).to_string().dimmed()),
            Constant::Str(string_id) => {
                write!(f, "\"{}\"", ctx.ty_ctx.get_string(*string_id).dimmed())
            }
            Constant::Enum { r#enum, member_idx } => {
                let TypeKind::Enumerated { members } = ctx.ty_ctx.get_type(*r#enum) else {
                    unreachable!()
                };
                members[*member_idx as usize].fmt_with_ctx(ctx, state, f)
            }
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
        match ctx.ty_ctx.get_type(*self) {
            TypeKind::Enumerated { members } => {
                f.write_char('(')?;
                fmt_pretty_sep::<_, _, ','>(ctx, state, members, f)?;
                f.write_char(')')
            }
            TypeKind::Subrange { host_type, lower, upper } => {
                write!(
                    f,
                    "{}..{}:",
                    lower.to_string().bright_green(),
                    upper.to_string().bright_green()
                )?;
                TypeId::from(*host_type).fmt_with_ctx(ctx, state, f)
            }
            TypeKind::Integer => write!(f, "{}", "integer".green()),
            TypeKind::Real => write!(f, "{}", "real".green()),
            TypeKind::Boolean => write!(f, "{}", "boolean".green()),
            TypeKind::Char => write!(f, "{}", "char".green()),
            TypeKind::Text => write!(f, "{} of {}", "file".green(), "char".green()),
            TypeKind::Array { packed, index, elem } => {
                if *packed {
                    write!(f, "{} ", "packed".purple())?;
                }
                write!(f, "{} ", "array".purple())?;
                f.write_char('[')?;
                TypeId::from(*index).fmt_with_ctx(ctx, state, f)?;
                f.write_str("] of ")?;
                elem.fmt_with_ctx(ctx, state, f)
            }
            TypeKind::Record { packed, fixed, variant } => {
                if *packed {
                    write!(f, "{} ", "packed".purple())?;
                }
                write!(f, "{} ", "record".purple())?;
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

                write!(f, "{}", "end".purple())
            }
            TypeKind::Set { packed, member_ty } => {
                if *packed {
                    f.write_str(&"packed ".purple())?;
                }
                f.write_str("of ")?;
                TypeId::from(*member_ty).fmt_with_ctx(ctx, state, f)
            }
            TypeKind::File(component) => {
                f.write_str(&"file ".purple())?;
                f.write_str("of ")?;
                component.fmt_with_ctx(ctx, state, f)
            }
            TypeKind::Pointer(domain) => {
                f.write_str(&"pointer".purple())?;
                f.write_str("of ")?;
                domain.fmt_with_ctx(ctx, state, f)
            }
            TypeKind::PointerOfT => unreachable!(),
            TypeKind::SetOfT => unreachable!(),
        }
    }
}

impl<'ctx, 'lso, T: Copy + Into<DefId>> PrettyDisplay<ProgCtx<'ctx, 'lso>> for T {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        _state: Self::S,
        f: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        write!(
            f,
            "{}",
            match ctx.ty_ctx.get_def((*self).into()) {
                DefPoint::BuiltinConst(bc) => bltn(bc),
                DefPoint::BuiltinType(bt) => bltn(bt),
                DefPoint::BuiltinVar(bv) => bltn(bv),
                DefPoint::BuiltinProc(bp) => bltn(bp),
                DefPoint::BuiltinFunc(bf) => bltn(bf),
                DefPoint::UserDef { name, kind: _, span: _ } => ctx.rodeo.resolve(name).bright_blue(),
                DefPoint::WithRecordVar { r#type: _, span: _ } => "<with-record-var>".dimmed(),
            }
        )
    }
}

fn bltn<T>(x: &T) -> ColoredString
where
    T: Copy,
    &'static str: From<T>,
{
    <&'static str>::from(*x).dimmed()
}
