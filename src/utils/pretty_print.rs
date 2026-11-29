use std::fmt::{self, Display, Formatter, Write};

pub trait PrettyDisplay<C> {
    type S: Default + Copy;

    fn fmt_with_ctx(&self, ctx: &C, state: Self::S, f: &mut Formatter<'_>) -> fmt::Result;
}

pub fn fmt_pretty_sep<C, T: PrettyDisplay<C>, const SEP: char>(
    ctx: &C,
    state: T::S,
    xs: &[T],
    f: &mut Formatter<'_>,
) -> fmt::Result {
    match xs {
        &[] => Ok(()),
        [sole] => sole.fmt_with_ctx(ctx, state, f),
        [first, rest @ ..] => {
            first.fmt_with_ctx(ctx, state, f)?;
            for def in rest {
                f.write_char(SEP)?;
                f.write_char(' ')?;
                def.fmt_with_ctx(ctx, state, f)?;
            }
            Ok(())
        }
    }
}

pub struct WithCtx<'a, C, T: PrettyDisplay<C>> {
    ctx: C,
    /// Needs to be a `RefCell` due to Display::fmt having a `&self` receiver
    state: T::S,
    data: &'a T,
}

impl<T, C> WithCtx<'_, C, T> where T: PrettyDisplay<C> {}

impl<C, T: PrettyDisplay<C>> Display for WithCtx<'_, C, T> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        self.data.fmt_with_ctx(&self.ctx, self.state, f)
    }
}

pub fn wrap<'a, 'ctx, C, T: PrettyDisplay<C>>(
    ctx: C,
    data: &'a T,
    state: Option<T::S>,
) -> WithCtx<'a, C, T> {
    WithCtx { ctx, state: state.unwrap_or_default(), data }
}
