//! mmmm tasty 🤤🤤🤤
use std::{
    fmt::{self, Debug},
    ops::Deref,
};

use crate::{ast::UnspanIdent, sema::context::TypeId};

pub mod expr;
pub mod pretty;
pub mod program;
pub mod stmt;

pub struct Typed<T> {
    pub node: T,
    pub r#type: TypeId,
}

impl<T: Debug> Debug for Typed<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        Debug::fmt(&self.node, f)?;
        f.write_str(" : ")?;
        Debug::fmt(&self.r#type, f)
    }
}

impl<T: Clone> Clone for Typed<T> {
    fn clone(&self) -> Self {
        Typed { r#type: self.r#type, node: self.node.clone() }
    }
}

impl<T> Typed<T> {
    pub fn map<U>(self, f: impl FnOnce(T) -> U) -> Typed<U> {
        Typed { node: f(self.node), r#type: self.r#type }
    }

    pub fn as_ref(&self) -> Typed<&T> {
        Typed { r#type: self.r#type, node: &self.node }
    }
}

impl<T: Deref> Typed<T> {
    pub fn as_deref(&self) -> Typed<&T::Target> {
        Typed { r#type: self.r#type, node: Deref::deref(&self.node) }
    }
}

pub type TypedIdent = Typed<UnspanIdent>;
