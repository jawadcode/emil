use std::fmt::{self, Write};

use lasso::Rodeo;

use colored::{ColoredString, Colorize};

use crate::{
    sema::context::{Constant, DefId, DefPoint, TypeId, TypeKind, TypingContext},
    tast::program::{Block, ConstDef, Program},
    utils::{
        DisplayConj,
        pretty_print::{PrettyDisplay, comma_sep, wrap},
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
        comma_sep(ctx, state, params, f)?;
        write!(f, ")\n")?;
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
            "{indent}{} {}\n{indent}{}",
            "label".purple(),
            DisplayConj(label_decls),
            "const ".purple()
        )?;
        for const_def in const_defs {
            let ConstDef { name, def, value, r#type } = const_def;
            write!(f, "{} : ", ctx.rodeo.resolve(name).bright_blue())?;
            (*r#type).fmt_with_ctx(ctx, state, f)?;
            f.write_str(" = ")?;
            value.fmt_with_ctx(ctx, state, f)?;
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
                comma_sep(ctx, state, members, f)?;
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
            TypeKind::Text => write!(f, "{} of {}", "File".green(), "Char".green()),
            TypeKind::Array { packed, index, elem } => todo!(),
            TypeKind::Record { packed, fixed, variant } => todo!(),
            TypeKind::Set { packed, member_ty } => todo!(),
            TypeKind::File(type_id) => todo!(),
            TypeKind::Pointer(type_id) => todo!(),
            TypeKind::PointerOfT => todo!(),
            TypeKind::SetOfT => todo!(),
        }
    }
}

impl<'ctx, 'lso, T: Copy + Into<DefId>> PrettyDisplay<ProgCtx<'ctx, 'lso>> for T {
    type S = usize;

    fn fmt_with_ctx(
        &self,
        ctx: &ProgCtx<'ctx, 'lso>,
        state: Self::S,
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
                DefPoint::UserDef { name, kind, span } => ctx.rodeo.resolve(name).bright_blue(),
                // DefPoint::UserDef { name, kind, span } => match kind {
                //     DefKind::ProgramParam => todo!(),
                //     DefKind::Const { r#type, value } => todo!(),
                //     DefKind::Type(type_id) => todo!(),
                //     DefKind::Var(type_id) => todo!(),
                //     DefKind::Field { record, r#type } => todo!(),
                //     DefKind::WithFieldAlias { record_var, field, r#type } => todo!(),
                //     DefKind::EnumMember { r#type, ordinal } => todo!(),
                //     DefKind::Proc(proc_sig) => todo!(),
                //     DefKind::Func(func_sig) => todo!(),
                //     DefKind::Param { kind, routine } => todo!(),
                //     DefKind::ConformArrayBound { r#type, routine } => todo!(),
                // },
                DefPoint::WithRecordVar { r#type, span } => "<with-record-var>".dimmed(),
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
