use lasso::Rodeo;
use strum::{EnumIter, IntoStaticStr};

use crate::ast::UnspanIdent;

use super::context::{Constant, DefPoint};

pub trait Builtin: Into<&'static str> + Copy {
    fn def_point(self) -> DefPoint;

    fn entry(self, rodeo: &mut Rodeo) -> (UnspanIdent, DefPoint) {
        let ident: &str = self.into();
        (rodeo.get_or_intern(ident), self.def_point())
    }
}

#[derive(Debug, Clone, Copy, EnumIter, IntoStaticStr)]
#[strum(serialize_all = "lowercase")]
pub enum BuiltinConst {
    True,   // : boolean
    False,  // : boolean
    Maxint, // : integer
}

impl BuiltinConst {
    pub const fn get_type(self) -> BuiltinType {
        match self {
            BuiltinConst::True => BuiltinType::Boolean,
            BuiltinConst::False => BuiltinType::Boolean,
            BuiltinConst::Maxint => BuiltinType::Integer,
        }
    }
}

impl Builtin for BuiltinConst {
    fn def_point(self) -> DefPoint {
        DefPoint::BuiltinConst(self)
    }
}

impl From<BuiltinConst> for Constant {
    fn from(value: BuiltinConst) -> Self {
        match value {
            BuiltinConst::True => Constant::Bool(true),
            BuiltinConst::False => Constant::Bool(false),
            BuiltinConst::Maxint => Constant::Int(i64::MAX),
        }
    }
}

#[derive(Debug, Clone, Copy, EnumIter, IntoStaticStr)]
#[strum(serialize_all = "lowercase")]
pub enum BuiltinType {
    Integer,
    Real,
    Boolean,
    Char,
    Text,
}

impl Builtin for BuiltinType {
    fn def_point(self) -> DefPoint {
        DefPoint::BuiltinType(self)
    }
}

#[derive(Debug, Clone, Copy, EnumIter, IntoStaticStr)]
#[strum(serialize_all = "lowercase")]
pub enum BuiltinVar {
    Input,  // : text
    Output, // : text
}

impl Builtin for BuiltinVar {
    fn def_point(self) -> DefPoint {
        DefPoint::BuiltinVar(self)
    }
}

#[derive(Debug, Clone, Copy, EnumIter, IntoStaticStr)]
#[strum(serialize_all = "lowercase")]
pub enum BuiltinFunc {
    // function[T: integer | real] (n: T): T
    Abs,
    Sqr,

    // function (n: integer | real): real
    Sin,
    Cos,
    Exp,
    Ln,
    Sqrt,
    Arctan,

    // function (n: real): integer
    Trunc,
    Round,

    // function[T: Ordinal] (o: T): integer
    Ord,

    // function (integer): char
    Chr,

    // function[T: Ordinal] (o: T): T
    Succ,
    Pred,

    // function (n: integer): bool
    Odd,

    // function (f: file of T): bool
    Eof,

    // function (f: text): bool
    Eoln,
}

impl Builtin for BuiltinProc {
    fn def_point(self) -> DefPoint {
        DefPoint::BuiltinProc(self)
    }
}

#[derive(Debug, Clone, Copy, EnumIter, IntoStaticStr)]
#[strum(serialize_all = "lowercase")]
pub enum BuiltinProc {
    // procedure (p: ^T, ...$case_constant)
    New,
    Dispose,

    // Note: for `File of T` to be well-formed, ∄ U. T : File of U

    // procedure[T] (f: File of T)
    Rewrite,
    Reset,
    Get,
    Put,

    // Note: `Text` and `File of Char` are distinct types 🤦‍♂️
    // Note: Any defaulting to `Output` requires it to have been declared in the program parameter list

    // procedure (f: Text = Output, ...$write_parameter: Integer | Real | Char | Bool | String)
    // procedure[T, ...Ws] (f: File of T, ...parameters: ...Ws) where ...Ws ~= T
    Write,
    // procedure (f: Text = Output, ...$write_parameter: Integer | Real | Char | Bool | String)
    Writeln,
    // Note: For write parameters, only Reals can have the 2nd `FractionalDigits` specifier

    // procedure (f: Text = Output, ...$variable: Real | String | Char | Integer)
    // procedure[T, ...Ws] (f: File of T, ...$variable: ...Ws) where ...Ws ~= T
    Read,
    // procedure (f: Text = Output, ...$variable: Char | Integer | Real)
    Readln,

    // procedure[T] (a: Array [a_start..a_end: integer] of T, i: Integer,
    //               z: Packed Array [z_start..z_end: integer] of T)
    Pack,
    // procedure[T] (z: Packed Array [z_start..z_end: integer] of T,
    //               i: Integer, a: Array [a_start..a_end: integer] of T)
    Unpack,

    // procedure (f: text)
    Page,
}

impl Builtin for BuiltinFunc {
    fn def_point(self) -> DefPoint {
        DefPoint::BuiltinFunc(self)
    }
}
