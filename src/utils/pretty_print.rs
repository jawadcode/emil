use std::{
    cell::RefCell,
    fmt::{self, Debug, Display, Formatter, Write},
    ops::DerefMut,
};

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

/// Warning: Consumes the Iterator
pub struct Pretties<I, S>(RefCell<I>, S);

impl<T, I: Iterator<Item = T>, S: Display> Pretties<I, S> {
    pub fn new(iter: I, sep: S) -> Self {
        Self(RefCell::new(iter), sep)
    }
}

impl<'a, C, T, I, S> PrettyDisplay<C> for Pretties<I, S>
where
    T: PrettyDisplay<C> + 'a,
    I: Iterator<Item = &'a T>,
    S: Display,
{
    type S = T::S;

    fn fmt_with_ctx(&self, ctx: &C, state: Self::S, f: &mut Formatter<'_>) -> fmt::Result {
        let mut iter = self.0.borrow_mut();
        if let Some(first) = iter.next() {
            first.fmt_with_ctx(ctx, state, f)?;
        }
        for item in iter.deref_mut() {
            self.1.fmt(f)?;
            item.fmt_with_ctx(ctx, state, f)?;
        }
        Ok(())
    }
}

/// Warning: Consumes the Iterator
pub struct PrettiesCopy<I, S>(RefCell<I>, S);

impl<T, I: Iterator<Item = T>, S: Display> PrettiesCopy<I, S> {
    pub fn new(iter: I, sep: S) -> Self {
        Self(RefCell::new(iter), sep)
    }
}

impl<C, T, I, S> PrettyDisplay<C> for PrettiesCopy<I, S>
where
    T: PrettyDisplay<C> + Copy,
    I: Iterator<Item = T>,
    S: Display,
{
    type S = T::S;

    fn fmt_with_ctx(&self, ctx: &C, state: Self::S, f: &mut Formatter<'_>) -> fmt::Result {
        let mut iter = self.0.borrow_mut();
        if let Some(first) = iter.next() {
            first.fmt_with_ctx(ctx, state, f)?;
        }
        for item in iter.deref_mut() {
            self.1.fmt(f)?;
            item.fmt_with_ctx(ctx, state, f)?;
        }
        Ok(())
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

impl<C, T: PrettyDisplay<C>> Debug for WithCtx<'_, C, T> {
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
