#![allow(unused)] // Better to have it and not need it than to need it and not have it

use std::fmt::{self, Display};

pub mod pretty_print;
pub mod span;

pub use span::*; // TODO: Delete this

pub fn trim_ends(s: &str) -> &str {
    &s[1..(s.len() - 1)]
}

pub struct DisplayDisj<'a, T: Display>(pub &'a [T]);

// pub struct DisplayItems<T: Display, I: Iterator<Item = T>> {
//     iter: RefCell<I>,
//     final_sep: &'static str,
// }

impl<T: Display> Display for DisplayDisj<'_, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.0 {
            [] => Ok(()),
            [kind] => Display::fmt(kind, f),
            [first, mid @ .., last] => {
                Display::fmt(first, f)?;
                for kind in mid {
                    f.write_str(", ")?;
                    Display::fmt(kind, f)?;
                }
                f.write_str(" or ")?;
                Display::fmt(last, f)
            }
        }
    }
}

pub struct DisplayConj<'a, T: Display>(pub &'a [T]);

impl<T: Display> Display for DisplayConj<'_, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.0 {
            [] => Ok(()),
            [kind] => Display::fmt(kind, f),
            [first, rest @ ..] => {
                Display::fmt(first, f)?;
                for kind in rest {
                    f.write_str(", ")?;
                    Display::fmt(kind, f)?;
                }
                Ok(())
            }
        }
    }
}

/// The venerable `Arrow.(>>>)`
pub fn then<A, B, C, F, G>(f: F, g: G) -> impl FnOnce(A) -> C
where
    F: FnOnce(A) -> B,
    G: FnOnce(B) -> C,
{
    |x| g(f(x))
}
