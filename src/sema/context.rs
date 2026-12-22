use std::{
    collections::HashMap,
    fmt::{self, Debug, Display},
    ops::RangeInclusive,
};

use crate::{
    ast::{
        UnspanIdent,
        program::{ConstExpr, SubrangeBound},
    },
    sema::{
        Expected,
        builtins::{Builtin, BuiltinVar},
    },
    utils::{Span, Spanned},
};

use super::{
    AnalysisError, AnalysisResult,
    builtins::{BuiltinConst, BuiltinFunc, BuiltinProc, BuiltinType},
};
use crate::ast::program::{
    self as p, OrdinalType as AOrdTy, Type as ATy, UnpackedStructuredType as AUnpackStructTy,
};

use lasso::{Rodeo, Spur};

pub struct TypingContext {
    types: Vec<TypeKind>,
    // Just for debugging, since we resolve types pretty eagerly
    type_names: HashMap<TypeId, UnspanIdent>,
    defs: Vec<DefPoint>,
    strings: Rodeo,
    canonical_sets: HashMap<(OrdinalTypeId, bool), TypeId>,
    scopes: Vec<Scope>,
    // TODO: This feels jank, maybe move it into a separate struct
    pub integer: OrdinalTypeId,
    pub real: TypeId,
    pub boolean: OrdinalTypeId,
    pub char: OrdinalTypeId,
    pub text: TypeId,
    pub pointer_of_t: TypeId,
    pub set_of_t: TypeId,
}

#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub struct TypeId(usize);

#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub struct OrdinalTypeId(usize);

impl From<OrdinalTypeId> for TypeId {
    fn from(value: OrdinalTypeId) -> Self {
        TypeId(value.0)
    }
}

#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub struct StringId(Spur);

impl Display for StringId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "string{}", self.0.into_inner())
    }
}

#[derive(Debug, PartialEq, Clone, Copy)]
pub enum Constant {
    Int(i64),
    Real(f64),
    Bool(bool),
    Char(u8),
    Str(StringId),
    Enum { r#enum: TypeId, member_idx: i64 },
    // Constants should be fully resolved on insertion so we shouldn't need this anymore
    // Ident {
    //     is_pos: bool,
    //     name: UnspanIdent,
    //     r#type: TypeId,
    // },
}

// Intentionally not `PartialEq`, only `TypeId` should have equality.
#[derive(Debug, Clone)]
pub enum TypeKind {
    Enumerated {
        members: Vec<EnumMemberId>,
    },
    Subrange {
        host_type: OrdinalTypeId,
        lower: i64, // All possible subrange bounds can be represented as an integer,
        upper: i64, // reals are not an ordinal-type and thus are not allowed.
    },
    Integer,
    Real,
    Boolean,
    Char,
    Text,
    // // TypeKinds should be fully resolved on insertion so we shouldn't need this anymore
    // Ident(UnspanIdent),
    Array {
        packed: bool,
        index: OrdinalTypeId,
        elem: TypeId,
    },
    Record {
        packed: bool,
        fixed: Vec<FieldId>,
        variant: Option<VariantPart>,
    },
    Set {
        packed: bool,
        member_ty: OrdinalTypeId,
    },
    File(TypeId),
    Pointer(TypeId),

    /// The type of `nil`
    PointerOfT,
    /// The type of `[]`
    SetOfT,
}

#[derive(Debug, Clone)]
pub struct VariantPart {
    pub tag_field: Option<FieldId>,
    pub tag_type: TypeId,
    pub variants: Vec<Variant>,
}

#[derive(Debug, Clone)]
pub struct Variant {
    pub case_labels: Vec<Constant>,
    pub fields: FieldList,
}

#[derive(Default, Debug, Clone)]
pub struct FieldList {
    pub fixed: Vec<FieldId>,
    pub variant: Option<VariantPart>,
}

#[derive(Default, Debug, Clone)]
pub struct Scope {
    labels: HashMap<u16, Span>,
    idents: HashMap<UnspanIdent, DefId>,
}

impl Scope {
    pub fn insert(&mut self, name: UnspanIdent, def: DefId) {
        self.idents.insert(name, def);
    }
}

#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub struct DefId(usize);

/* 'Subtype's of `DefId` */

// These types exist as contracts that a definition is of a particular kind
// Alongside lossy conversions back to `DefId` for convenience

#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub struct ProgramParamId(usize);

impl From<ProgramParamId> for DefId {
    fn from(value: ProgramParamId) -> Self {
        DefId(value.0)
    }
}

#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub struct FieldId(usize);
impl From<FieldId> for DefId {
    fn from(value: FieldId) -> Self {
        DefId(value.0)
    }
}

#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub struct EnumMemberId(usize);
impl From<EnumMemberId> for DefId {
    fn from(value: EnumMemberId) -> Self {
        DefId(value.0)
    }
}

#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub struct ConstDefId(usize);
impl From<ConstDefId> for DefId {
    fn from(value: ConstDefId) -> Self {
        DefId(value.0)
    }
}

#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub struct FuncId(usize);
impl From<FuncId> for DefId {
    fn from(value: FuncId) -> Self {
        DefId(value.0)
    }
}

#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub struct ProcId(usize);
impl From<ProcId> for DefId {
    fn from(value: ProcId) -> Self {
        DefId(value.0)
    }
}

#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub struct ParamId(usize);
impl From<ParamId> for DefId {
    fn from(value: ParamId) -> Self {
        DefId(value.0)
    }
}

#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub struct WithRecordVarId(usize);
impl From<WithRecordVarId> for DefId {
    fn from(value: WithRecordVarId) -> Self {
        DefId(value.0)
    }
}

impl Display for WithRecordVarId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "#{}", self.0)
    }
}

#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub struct WithFieldAliasId(usize);
impl From<WithFieldAliasId> for DefId {
    fn from(value: WithFieldAliasId) -> Self {
        DefId(value.0)
    }
}

#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub struct ConformArrayBoundId(usize);
impl From<ConformArrayBoundId> for DefId {
    fn from(value: ConformArrayBoundId) -> Self {
        DefId(value.0)
    }
}

/// A `defining-point` as per the standard
#[derive(Debug, Clone)]
pub enum DefPoint {
    BuiltinConst(BuiltinConst),
    BuiltinType(BuiltinType),
    BuiltinVar(BuiltinVar),
    BuiltinProc(BuiltinProc),
    BuiltinFunc(BuiltinFunc),
    UserDef { name: UnspanIdent, kind: DefKind, span: Span },
    WithRecordVar { r#type: TypeId, span: Span },
}

#[derive(Debug, Clone)]
pub enum DefKind {
    ProgramParam,
    // TODO: Rename to `ConstDef` mayhaps?
    Const {
        r#type: TypeId,
        value: Constant,
    },
    // TODO: Same for these two??
    Type(TypeId),
    Var(TypeId),
    Field {
        record: TypeId,
        r#type: TypeId,
    },
    WithFieldAlias {
        record_var: WithRecordVarId,
        field: FieldId,
        r#type: TypeId,
    },
    // `ordinal` would ideally be a u32/u64 but we want it to line up with the
    // type of subrange bounds which are i64
    EnumMember {
        r#type: TypeId,
        ordinal: i64,
    },
    Proc(ProcSig),
    Func(FuncSig),
    Param {
        kind: ParamKind,
        /// Guaranteed to be `DefPoint::UserDef { kind: DefKind::Proc(_) | DefKind::Func(_), .. }`
        routine: DefId,
    },
    ConformArrayBound {
        r#type: OrdinalTypeId,
        /// Guaranteed to be `DefPoint::UserDef { kind: DefKind::Proc(_) | DefKind::Func(_), .. }`
        routine: DefId,
    }, /* conformant array bound */
}

#[derive(Debug, Clone)]
pub enum ParamKind {
    Value(ParamType),
    Var(ParamType),
    Proc(Vec<ParamSection>),
    Func { params: Vec<ParamSection>, result: TypeId },
}

#[derive(Debug, Clone)]
pub enum ParamType {
    TypeIdent(TypeId),
    ArraySchema(ArraySchema),
}

#[derive(Debug, Clone)]
pub enum ArraySchema {
    Packed { index: IndexTypeSpec, elem: TypeId },
    Unpacked { indices: Vec<IndexTypeSpec> },
}

#[derive(Debug, Clone)]
pub struct IndexTypeSpec {
    lower: i64,
    upper: i64,
    host_type: OrdinalTypeId,
}

#[derive(Debug, Clone)]
pub struct ProcSig {
    pub params: Vec<ParamSection>,
    /// For the purposes of forward-declaration
    pub has_body: bool,
}

// impl ProcSig {
//     pub fn params_iter(&self) -> ParamIter<'_> {
//         ParamIter { params: &self.params, section_cursor: 0, param_cursor: 0 }
//     }
// }

#[derive(Debug, Clone)]
pub struct FuncSig {
    pub params: Vec<ParamSection>,
    pub result: TypeId,
    /// For the purposes of forward-declaration
    pub has_body: bool,
}

impl FuncSig {
    pub fn params_iter(&self) -> ParamIter<'_> {
        ParamIter { params: &self.params, section_cursor: 0, param_cursor: 0 }
    }
}

// Overkill but I don't want to waste allocations
pub struct ParamIter<'sig> {
    params: &'sig [ParamSection],
    section_cursor: usize,
    param_cursor: usize,
}

impl<'sig> ParamIter<'sig> {
    pub fn from(params: &'sig [ParamSection]) -> Self {
        ParamIter { params, section_cursor: 0, param_cursor: 0 }
    }
}

impl Iterator for ParamIter<'_> {
    type Item = ParamId;

    fn next(&mut self) -> Option<Self::Item> {
        if self.section_cursor < self.params.len() {
            match &self.params[self.section_cursor] {
                ParamSection::One(param_id) => {
                    self.section_cursor += 1;
                    Some(*param_id)
                }
                ParamSection::Many(param_ids) => {
                    if self.param_cursor == param_ids.len() {
                        self.section_cursor += 1;
                        self.param_cursor = 0;
                        self.next()
                    } else {
                        let param = param_ids[self.param_cursor];
                        self.param_cursor += 1;
                        Some(param)
                    }
                }
            }
        } else {
            None
        }
    }
}

#[derive(Debug, Clone)]
pub enum ParamSection {
    One(ParamId),
    // TODO: Use a `smallvec::SmallVec`
    Many(Vec<ParamId>),
}

impl TypingContext {
    pub fn new(idents: impl Iterator<Item = (UnspanIdent, DefPoint)>) -> Self {
        let types = Vec::from([
            TypeKind::Integer,
            TypeKind::Real,
            TypeKind::Boolean,
            TypeKind::Char,
            TypeKind::Text,
            TypeKind::PointerOfT,
            TypeKind::SetOfT,
        ]);

        let (integer, real, boolean, char, text, pointer_of_t, set_of_t) = (
            OrdinalTypeId(0),
            TypeId(1),
            OrdinalTypeId(2),
            OrdinalTypeId(3),
            TypeId(4),
            TypeId(5),
            TypeId(6),
        );

        let mut defs = Vec::new();

        let idents = idents
            .map(|(name, def)| {
                defs.push(def);
                (name, DefId(defs.len() - 1))
            })
            .collect();

        Self {
            types,
            type_names: HashMap::new(),
            defs,
            strings: Rodeo::default(),
            canonical_sets: HashMap::new(),
            scopes: Vec::from([Scope { idents, ..Scope::default() }]),
            integer,
            real,
            boolean,
            char,
            text,
            pointer_of_t,
            set_of_t,
        }
    }

    // Instead of reserving a placeholder we just predict the TypeId using the length
    // of the arena, hopefully this doesn't come back to bite me :P
    pub fn convert_type(
        &mut self,
        ty: Spanned<&ATy>,
        name: Option<UnspanIdent>,
    ) -> Result<TypeId, AnalysisError> {
        match ty.node {
            ATy::Ordinal(ordinal_type) => {
                self.convert_ordinal_type(ordinal_type, ty.span, name).map(|ord| ord.into())
            }
            ATy::Structured { packed, r#type } => {
                let packed = packed.is_some();
                let res = match &r#type.node {
                    AUnpackStructTy::Array { indices, elem } => self.convert_array_type(
                        packed,
                        indices.as_ref().map(AsRef::as_ref),
                        elem.as_ref(),
                        ty.span,
                        name,
                    ),
                    AUnpackStructTy::Record(field_list) => {
                        self.convert_record_type(packed, field_list)
                    }
                    AUnpackStructTy::Set(elem) => self
                        .convert_ordinal_type(elem, ty.span, None)
                        .map(|elem| self.fresh(TypeKind::Set { packed, member_ty: elem })),
                    AUnpackStructTy::File(r#type) => self
                        .convert_type(r#type.as_ref(), None)
                        .map(|component| self.fresh(TypeKind::File(component))),
                }?;
                if let Some(name) = name {
                    self.type_names.insert(res, name);
                }
                Ok(res)
            }
            ATy::Pointer(pointee) => {
                self.lookup_type(*pointee, ty.span).map(|ty| self.fresh(TypeKind::Pointer(ty)))
            }
            ATy::Ident(spur) => self.lookup_type(*spur, ty.span),
        }
    }

    fn convert_ordinal_type(
        &mut self,
        ordinal_type: &AOrdTy,
        ty_span: Span,
        name: Option<UnspanIdent>,
    ) -> AnalysisResult<OrdinalTypeId> {
        match ordinal_type {
            AOrdTy::Enumerated(members) => {
                let res = self.convert_enumerated_type(members)?;
                name.map(|name| self.type_names.insert(res.into(), name));
                Ok(res)
            }
            AOrdTy::Subrange { lower, upper } => {
                self.convert_subrange_type(lower.as_ref(), upper.as_ref(), ty_span)
            }
            AOrdTy::Ident(name) => self.convert_ordinal_type_ident(*name, ty_span),
        }
    }

    fn convert_enumerated_type(
        &mut self,
        members: &[Spanned<UnspanIdent>],
    ) -> AnalysisResult<OrdinalTypeId> {
        let enum_ty = TypeId(self.types.len());
        let members = members
            .iter()
            .enumerate()
            .map(|(i, member)| self.insert_enum_member(member.node, member.span, enum_ty, i as i64))
            .collect::<AnalysisResult<Vec<_>>>()?;
        let ty = TypeKind::Enumerated { members };

        Ok(OrdinalTypeId(self.fresh(ty).0))
    }

    fn convert_subrange_type(
        &mut self,
        lower: Spanned<&SubrangeBound>,
        upper: Spanned<&SubrangeBound>,
        ty_span: Span,
    ) -> AnalysisResult<OrdinalTypeId> {
        let (host_type, lower, upper) = self.check_subrange(lower, upper, ty_span)?;
        let ty = TypeKind::Subrange { host_type, lower, upper };

        Ok(OrdinalTypeId(self.fresh(ty).0))
    }

    fn check_subrange(
        &self,
        lower: Spanned<&SubrangeBound>,
        upper: Spanned<&SubrangeBound>,
        subr_span: Span,
    ) -> AnalysisResult<(OrdinalTypeId, i64, i64)> {
        let (lower_type, lower_ord) = self.resolve_subrange_bound(lower, subr_span)?;
        let (upper_type, upper_ord) = self.resolve_subrange_bound(upper, subr_span)?;

        if lower_ord > upper_ord {
            Err(AnalysisError::InvertedSubrangeBounds {
                span: subr_span,
                start_ord: lower_ord,
                start_span: lower.span,
                end_ord: upper_ord,
                end_span: upper.span,
            })
        } else {
            // Due to the fact that Standard Pascal constant-definitions cannot have type annotations, it's not possible
            // for a constant to be of subrange-type or any kind of type alias (these would be resolved anyways) meaning
            // a simple `OrdinalTypeId` equality check is sufficient.
            if lower_type == upper_type {
                Ok((lower_type, lower_ord, upper_ord))
            } else {
                Err(AnalysisError::TypeMismatch {
                    got: upper_type.into(),
                    at: upper.span,
                    expected: Expected::One(lower_type.into()),
                    reason: subr_span,
                })
            }
        }
    }

    const ORD_MSG: &'static str =
        "constant or literal of type integer, boolean, char, or an enumerated-type member";

    fn resolve_subrange_bound(
        &self,
        bound: Spanned<&SubrangeBound>,
        subr_span: Span,
    ) -> Result<(OrdinalTypeId, i64), AnalysisError> {
        match bound.node.lit {
            p::SubrangeBoundLiteral::UIntLit(num) => Ok((self.integer, num as i64)),
            p::SubrangeBoundLiteral::Ident(name) => {
                let def = self.lookup(name, bound.span)?;

                match &self.defs[def.0] {
                    DefPoint::BuiltinConst(BuiltinConst::True) => Ok((self.boolean, 1)),
                    DefPoint::BuiltinConst(BuiltinConst::False) => Ok((self.boolean, 0)),
                    DefPoint::BuiltinConst(BuiltinConst::Maxint) => Ok((self.integer, i64::MAX)),
                    DefPoint::UserDef { kind: DefKind::Const { r#type, value }, span, .. } => {
                        let ty = self.check_bound_ordinality(*r#type, *span, subr_span)?;

                        let ord = match value {
                            Constant::Int(num) => *num,
                            Constant::Bool(bln) => {
                                if *bln {
                                    1
                                } else {
                                    0
                                }
                            }
                            Constant::Char(chr) => *chr as i64,
                            Constant::Enum { r#enum: _, member_idx } => *member_idx,
                            // Assumption: Constant defs are resolved fully at definition time meaning there are no
                            // more references to other constant-identifiers left.
                            _ => {
                                return Err(AnalysisError::MismatchDef {
                                    got: def,
                                    // at: bound.span,
                                    expected: Self::ORD_MSG,
                                    origin: subr_span,
                                });
                            }
                        };

                        Ok((ty, ord))
                    }
                    DefPoint::UserDef { kind: DefKind::EnumMember { r#type, ordinal }, .. } => {
                        Ok((OrdinalTypeId(r#type.0), *ordinal))
                    }
                    _ => {
                        Err(AnalysisError::MismatchDef {
                            got: def,
                            // at: bound.span,
                            expected: Self::ORD_MSG,
                            origin: subr_span,
                        })
                    }
                }
            }
        }
    }

    fn check_bound_ordinality(
        &self,
        r#type: TypeId,
        bound_span: Span,
        subr_span: Span,
    ) -> AnalysisResult<OrdinalTypeId> {
        let id = r#type.0;
        match self.types[id] {
            // It's not possible for a subrange bound identifier to be of another subrange-type because the type of a constant can
            // never be of subrange-type without a type annotation, which is non-standard
            TypeKind::Enumerated { .. }
            | TypeKind::Integer
            | TypeKind::Boolean
            | TypeKind::Char => Ok(OrdinalTypeId(id)),
            _ => Err(AnalysisError::TypeMismatch {
                got: r#type,
                at: bound_span,
                expected: Expected::Abstract(Self::ORD_MSG),
                reason: subr_span,
            }),
        }
    }

    fn convert_ordinal_type_ident(
        &mut self,
        name: UnspanIdent,
        origin: Span,
    ) -> AnalysisResult<OrdinalTypeId> {
        let def = self.lookup(name, origin)?;
        match self.defs[def.0] {
            DefPoint::BuiltinType(BuiltinType::Integer) => Ok(self.integer),
            DefPoint::BuiltinType(BuiltinType::Boolean) => Ok(self.boolean),
            DefPoint::BuiltinType(BuiltinType::Char) => Ok(self.char),
            DefPoint::UserDef { kind: DefKind::Type(r#type), .. } => match self.types[r#type.0] {
                TypeKind::Enumerated { .. }
                | TypeKind::Subrange { .. }
                | TypeKind::Integer
                | TypeKind::Boolean
                | TypeKind::Char => Ok(OrdinalTypeId(r#type.0)),
                _ => Err(AnalysisError::MismatchDef { got: def, expected: "ordinal type", origin }),
            },
            _ => Err(AnalysisError::MismatchDef { got: def, expected: "ordinal type", origin }),
        }
    }

    fn convert_array_type(
        &mut self,
        packed: bool,
        indices: Spanned<&[Spanned<AOrdTy>]>,
        elem: Spanned<&ATy>,
        _ty_span: Span,
        name: Option<UnspanIdent>,
    ) -> AnalysisResult<TypeId> {
        let Some((last_idx, rest)) = indices.node.split_last() else { unreachable!() };
        // TODO: Test this out properly
        // let init = self.fresh(TypeKind::Array {
        //     packed,
        //     index: self.convert_ordinal_type(&last_idx.node, last_idx.span, None)?,
        //     elem: self.convert_type(elem, None)?,
        // });
        // let ty = rest.iter().try_fold(init, |elem, idx| {
        //     self.convert_ordinal_type(&idx.node, idx.span, None)
        //         .map(|index| self.fresh(TypeKind::Array { packed, index, elem }))
        // });
        let mut ty = {
            let ty = TypeKind::Array {
                packed,
                index: self.convert_ordinal_type(&last_idx.node, last_idx.span, None)?,
                elem: self.convert_type(elem, None)?,
            };
            self.fresh(ty)
        };
        for index_type in rest.iter().rev() {
            let tk = TypeKind::Array {
                packed,
                index: self.convert_ordinal_type(&index_type.node, index_type.span, None)?,
                elem: ty,
            };
            ty = self.fresh(tk);
        }
        if let Some(name) = name {
            self.type_names.insert(ty, name);
        }
        Ok(ty)
    }

    fn convert_record_type(
        &mut self,
        packed: bool,
        fields: &p::FieldList,
    ) -> AnalysisResult<TypeId> {
        let ty = self.fresh(TypeKind::Record { packed, fixed: Vec::new(), variant: None });
        let FieldList { fixed, variant } = self.convert_field_list(fields, ty)?;
        self.update_type(ty, |ty| match ty {
            TypeKind::Record { fixed: placeholder_fixed, variant: placeholder_variant, .. } => {
                let _ = std::mem::replace(placeholder_fixed, fixed);
                let _ = std::mem::replace(placeholder_variant, variant);
            }
            _ => unreachable!(),
        });

        Ok(ty)
    }

    fn convert_field_list(
        &mut self,
        fields: &p::FieldList,
        record_ty: TypeId,
    ) -> AnalysisResult<FieldList> {
        let (fixed_part, variant_part): (&[Spanned<p::FixedFields>], Option<&p::VariantField>) =
            match fields {
                p::FieldList::FixedOnly(fixed) => (fixed, None),
                p::FieldList::Both(fixed, variant) => (&fixed.node, Some(&variant.node)),
                p::FieldList::VariantOnly(variant_field) => (&[], Some(variant_field)),
                p::FieldList::Empty => (&[], None),
            };

        let mut fixed = Vec::with_capacity(fixed_part.len());
        for fields in fixed_part.iter() {
            let ty = self.convert_type(fields.node.r#type.as_ref(), None)?;
            fixed.extend(
                fields
                    .node
                    .names
                    .node
                    .iter()
                    .map(|name| self.create_field(name.node, name.span, record_ty, ty)),
            );
        }

        let variant = variant_part
            .map(|p::VariantField { tag_field, tag_type, variants }| {
                let tag_type = self.lookup_type(tag_type.node, tag_type.span)?;
                let tag_field = tag_field.map(|tag_field| {
                    self.create_field(tag_field.node, tag_field.span, record_ty, tag_type)
                });
                let variants = variants
                    .node
                    .iter()
                    .map(|variant| self.convert_variant(tag_type, variant.as_ref(), record_ty))
                    .collect::<AnalysisResult<Vec<_>>>()?;

                Ok(VariantPart { tag_field, tag_type, variants })
            })
            .transpose()?;

        Ok(FieldList { fixed, variant })
    }

    fn convert_variant(
        &mut self,
        tag_type: TypeId,
        variant: Spanned<&p::Variant>,
        record_ty: TypeId,
    ) -> AnalysisResult<Variant> {
        let case_labels = variant
            .node
            .case_labels
            .node
            .iter()
            .map(|label| {
                let (r#type, r#const) = self.convert_constexpr(label.as_ref())?;
                // We can't just compare the type IDs because we need to check compatibility with string constants (i.e. that their indices are identical), whose types are not de-duplicated
                self.check_assign_compat(tag_type, r#type, label.span)?;
                Ok(r#const)
            })
            .collect::<AnalysisResult<_>>()?;

        let fields = self.convert_field_list(&variant.node.fields.node, record_ty)?;

        Ok(Variant { case_labels, fields })
    }

    pub fn convert_constexpr(
        &mut self,
        constexpr: Spanned<&p::ConstExpr>,
    ) -> AnalysisResult<(TypeId, Constant)> {
        match constexpr.node {
            ConstExpr::NumLitOrIdent { is_pos, lit } => {
                let sign = if is_pos.unwrap_or(true) { 1i64 } else { -1 };
                match *lit {
                    p::ConstExprNumLit::UIntLit(n) => {
                        Ok((self.integer.into(), Constant::Int(sign * (n as i64))))
                    }
                    p::ConstExprNumLit::URealLit(n) => {
                        Ok((self.real, Constant::Real(sign as f64 * n)))
                    }
                    p::ConstExprNumLit::Ident(name) => {
                        let def = self.lookup(name, constexpr.span)?;
                        match self.defs[def.0] {
                            DefPoint::BuiltinConst(bc) => Ok(self.builtin_const(bc)),
                            DefPoint::UserDef {
                                kind: DefKind::Const { r#type, value }, ..
                            } => Ok((r#type, value)),
                            DefPoint::UserDef {
                                kind: DefKind::EnumMember { r#type, ordinal },
                                ..
                            } => {
                                Ok((r#type, Constant::Enum { r#enum: r#type, member_idx: ordinal }))
                            }
                            _ => Err(AnalysisError::MismatchDef {
                                got: def,
                                expected: "constant or enumeration member",
                                origin: constexpr.span,
                            }),
                        }
                    }
                }
            }
            ConstExpr::StrLit(str) => {
                let str_type = self.infer_string(str);
                Ok((str_type, Constant::Str(self.get_or_intern_string(str))))
            }
            ConstExpr::CharLit(chr) => Ok((self.char.into(), Constant::Char(*chr))),
        }
    }

    pub fn infer_string(&mut self, s: &str) -> TypeId {
        if s.len() == 1 {
            self.char.into()
        } else {
            let index = self.make_subrange(self.integer, 1, s.len() as i64);
            let ty = TypeKind::Array { packed: true, index, elem: self.char.into() };
            self.fresh(ty)
        }
    }

    pub fn make_subrange(
        &mut self,
        host_type: OrdinalTypeId,
        lower: i64,
        upper: i64,
    ) -> OrdinalTypeId {
        // TODO: Make `OrdinalTypeId` correct by construction with a `fresh_ordinal_ty` method or similar
        // which asserts that `kind` is actually ordinal with `unreachable!()`.
        OrdinalTypeId(self.fresh(TypeKind::Subrange { host_type, lower, upper }).0)
    }

    pub fn fresh(&mut self, kind: TypeKind) -> TypeId {
        match kind {
            TypeKind::Integer => self.integer.into(),
            TypeKind::Real => self.real,
            TypeKind::Boolean => self.boolean.into(),
            TypeKind::Char => self.char.into(),
            TypeKind::Text => self.text,
            // Oops, this was wrong, canonicalisation of set types should only be performed as needed, not immediately
            // upon creation.
            // kind @ TypeKind::Set { packed, elem } => {
            //     if let Some(r#type) = self.canonical_sets.get(&(elem, packed)) {
            //         *r#type
            //     } else {
            //         self.types.push(kind);
            //         let id = TypeId(self.types.len() - 1);
            //         self.canonical_sets.insert((elem, packed), id);
            //         id
            //     }
            // }
            kind => {
                self.types.push(kind);
                TypeId(self.types.len() - 1)
            }
        }
    }

    // pub fn get_canonical_set(&mut self, packed: bool, elem: OrdinalTypeId) -> TypeId {
    //     if let Some(r#type) = self.canonical_sets.get(&(elem, packed)) {
    //         *r#type
    //     } else {
    //         self.types.push(TypeKind::Set { packed, elem });
    //         let id = TypeId(self.types.len() - 1);
    //         self.canonical_sets.insert((elem, packed), id);
    //         id
    //     }
    // }

    // Feels icky discarding all this type info, but factors are to be treated as their (canonical|super)-type
    // TODO: Consider if it is possible to bubble up information like subrange intervals as far as possible,
    // eliminating excess runtime checks, but also maintaining standards compliance.
    // Should be possible considering the standard does not specify at what point errors should occur.
    pub fn widen_type(&mut self, r#type: TypeId) -> TypeId {
        match *self.get_type(r#type) {
            TypeKind::Subrange { host_type, .. } => host_type.into(),
            TypeKind::Set { packed, member_ty: elem } => {
                if let Some(r#type) = self.canonical_sets.get(&(elem, packed)) {
                    *r#type
                } else {
                    self.types.push(TypeKind::Set { packed, member_ty: elem });
                    let id = TypeId(self.types.len() - 1);
                    self.canonical_sets.insert((elem, packed), id);
                    id
                }
            }
            _ => r#type,
        }
    }

    pub fn to_ordinal(
        &self,
        r#type: TypeId,
        at: Span,
        reason: Span,
    ) -> AnalysisResult<OrdinalTypeId> {
        match &self.types[r#type.0] {
            TypeKind::Enumerated { .. }
            | TypeKind::Subrange { .. }
            | TypeKind::Integer
            | TypeKind::Boolean
            | TypeKind::Char => Ok(OrdinalTypeId(r#type.0)),
            _ => Err(AnalysisError::TypeMismatch {
                got: r#type,
                at,
                expected: Expected::Abstract("ordinal type"),
                reason,
            }),
        }
    }

    // TODO: Pass more span information to `check_compat` and `check_assign_compat`

    pub fn check_compat(&self, t1: TypeId, t2: TypeId, origin: Span) -> AnalysisResult<()> {
        if t1 == t2 {
            return Ok(());
        }
        let char_ty: TypeId = self.char.into();
        match (&self.types[t1.0], &self.types[t2.0]) {
            // Subrange host types are always fully resolved so a simple eq-check is sufficient
            (
                TypeKind::Subrange { host_type: ht1, .. },
                TypeKind::Subrange { host_type: ht2, .. },
            ) if ht1 == ht2 => Ok(()),
            (
                TypeKind::Set { packed: p1, member_ty: elem1 },
                TypeKind::Set { packed: p2, member_ty: elem2 },
            ) if p1 == p2 => self.check_compat((*elem1).into(), (*elem2).into(), origin),
            // string-type = packed array [1..n] of char
            (
                &TypeKind::Array { packed: true, index: index1, elem: elem1 },
                &TypeKind::Array { packed: true, index: index2, elem: elem2 },
            ) if let (
                TypeKind::Subrange { lower: 1, upper: upper1, .. },
                TypeKind::Subrange { lower: 1, upper: upper2, .. },
            ) = (self.get_type(index1.into()), self.get_type(index2.into()))
                && upper1 == upper2
                && char_ty == elem1
                && char_ty == elem2 =>
            {
                Ok(())
            }
            _ => Err(AnalysisError::IncompatibleTypes { got: t2, expected: t1, origin }),
        }
    }

    /// Check whether the types `t1` and `t2` are 'assignment-compatible', with the check originating from source
    /// location `origin` (for error-reporting reasons).
    pub fn check_assign_compat(&self, t1: TypeId, t2: TypeId, origin: Span) -> AnalysisResult<()> {
        if t1 == t2 && !self.contains_file_type(t1) && !self.contains_file_type(t2) {
            return Ok(());
        }

        let char_ty: TypeId = self.char.into();
        match (&self.types[t1.0], &self.types[t2.0]) {
            // Implicit conversion 🤢
            (TypeKind::Real, TypeKind::Integer) => Ok(()),
            (
                TypeKind::Subrange { host_type, lower, upper },
                TypeKind::Subrange { host_type: host_type2, lower: lower2, upper: upper2 },
            ) => {
                if host_type != host_type2 {
                    Err(AnalysisError::SubrangeHostTypeMismatch { t1, t2, origin })
                } else if lower2 < lower || upper2 > upper {
                    Err(AnalysisError::SubrangeIntervalsMismatch { t1, t2, origin })
                } else {
                    Ok(())
                }
            }
            // Pretty sure an equality check is sufficient, as an assignment-compatible `other` will always be ordinal
            (TypeKind::Subrange { host_type, .. }, _) if TypeId::from(*host_type) == t2 => Ok(()),
            (_, TypeKind::Subrange { host_type, .. }) if TypeId::from(*host_type) == t1 => Ok(()),
            (
                TypeKind::Set { packed: p1, member_ty: elem1 },
                TypeKind::Set { packed: p2, member_ty: elem2 },
            ) if p1 == p2 => {
                let range1 = self.get_interval(*elem1);
                let range2 = self.get_interval(*elem2);
                if range1.start() <= range2.start() && range1.last() >= range2.last() {
                    Ok(())
                } else {
                    Err(AnalysisError::AssignIncompatTypes { got: t2, expected: t1, origin })
                }
            }
            // string-type = packed array [1..n] of char
            (
                &TypeKind::Array { packed: true, index: index1, elem: elem1 },
                &TypeKind::Array { packed: true, index: index2, elem: elem2 },
            ) if let (
                TypeKind::Subrange { lower: 1, upper: upper1, .. },
                TypeKind::Subrange { lower: 1, upper: upper2, .. },
            ) = (self.get_type(index1.into()), self.get_type(index2.into()))
                && upper1 == upper2
                && char_ty == elem1
                && char_ty == elem2 =>
            {
                Ok(())
            }
            _ => Err(AnalysisError::AssignIncompatTypes { got: t2, expected: t1, origin }),
        }
    }

    fn get_interval(&self, ord_ty: OrdinalTypeId) -> RangeInclusive<i64> {
        match &self.types[ord_ty.0] {
            TypeKind::Enumerated { members } => 0..=(members.len() as i64 - 1),
            TypeKind::Subrange { lower, upper, .. } => (*lower)..=(*upper),
            TypeKind::Integer => i64::MIN..=i64::MAX,
            TypeKind::Boolean => 0..=1,
            TypeKind::Char => 0..=(u8::MAX as i64),
            _ => unreachable!("expected ordinal type"),
        }
    }

    // TODO: Memoise this function with an `TypingContext::imperm_file_component: HashMap<TypeId, bool>`
    fn contains_file_type(&self, r#type: TypeId) -> bool {
        match &self.types[r#type.0] {
            TypeKind::Integer
            | TypeKind::Real
            | TypeKind::Boolean
            | TypeKind::Char
            | TypeKind::Enumerated { .. }
            | TypeKind::Subrange { .. }
            | TypeKind::Set { .. }
            | TypeKind::SetOfT => false,
            TypeKind::Array { elem, .. } => self.contains_file_type(*elem),
            TypeKind::Record { fixed, variant, .. } => {
                self.field_list_contains_file_type(fixed, variant.as_ref())
            }
            TypeKind::Pointer(r#type) => self.contains_file_type(*r#type),
            TypeKind::Text => true,
            TypeKind::File(_) => true,
            TypeKind::PointerOfT => unreachable!(""),
        }
    }

    fn field_list_contains_file_type(
        &self,
        fixed: &[FieldId],
        variant: Option<&VariantPart>,
    ) -> bool {
        fixed.iter().any(|field| {
            let DefPoint::UserDef { kind: DefKind::Field { r#type, .. }, .. } = self.defs[field.0]
            else {
                unreachable!()
            };
            self.contains_file_type(r#type)
        }) || variant.is_some_and(|VariantPart { tag_type, variants, .. }| {
            self.contains_file_type(*tag_type)
                || variants.iter().any(
                    |Variant { fields: FieldList { fixed, variant }, .. }| {
                        self.field_list_contains_file_type(fixed, variant.as_ref())
                    },
                )
        })
    }

    /// # Panics
    ///
    /// When passed a program parameter, constant, field, enum member, param, or conformant array bound it will panic as
    /// there are specialised methods for those that return a specialisation of [`DefId`].
    pub fn create_def(&mut self, name: UnspanIdent, kind: DefKind, span: Span) -> DefId {
        match kind {
            DefKind::Type(_) | DefKind::Var(_) | DefKind::Proc(_) | DefKind::Func(_) => {
                DefId(self.create(name, kind, span))
            }
            _ => unreachable!(),
        }
    }

    pub fn insert_def(
        &mut self,
        name: UnspanIdent,
        kind: DefKind,
        span: Span,
    ) -> AnalysisResult<DefId> {
        self.check_dup(name, span)?;
        let def = self.create_def(name, kind, span);
        self.curr_scope_mut().insert(name, def);
        Ok(def)
    }

    pub fn update_type(&mut self, r#type: TypeId, f: impl FnOnce(&mut TypeKind)) {
        f(&mut self.types[r#type.0])
    }

    // I really wish this didn't have to exist
    pub fn update_def(&mut self, def: DefId, f: impl FnOnce(&mut DefPoint)) {
        f(&mut self.defs[def.0])
    }

    pub fn insert_builtin<B: Builtin>(&mut self, bltn: B) -> DefId {
        self.defs.push(bltn.def_point());
        DefId(self.defs.len() - 1)
    }

    pub fn insert_program_param(
        &mut self,
        name: UnspanIdent,
        span: Span,
    ) -> AnalysisResult<ProgramParamId> {
        self.insert(name, DefKind::ProgramParam, span).map(ProgramParamId)
    }

    pub fn insert_const_def(
        &mut self,
        name: UnspanIdent,
        span: Span,
        value: Constant,
        r#type: TypeId,
    ) -> AnalysisResult<ConstDefId> {
        self.insert(name, DefKind::Const { r#type, value }, span).map(ConstDefId)
    }

    fn create_field(
        &mut self,
        name: UnspanIdent,
        span: Span,
        record: TypeId,
        r#type: TypeId,
    ) -> FieldId {
        let id = self.create(name, DefKind::Field { record, r#type }, span);
        FieldId(id)
    }

    // Not fallible due to with-blocks having their own scope, no possibility of duplication.
    pub fn create_with_record_var(&mut self, r#type: TypeId, span: Span) -> WithRecordVarId {
        self.defs.push(DefPoint::WithRecordVar { r#type, span });
        WithRecordVarId(self.defs.len() - 1)
    }

    // Not fallible because it is only done
    pub fn insert_with_field_alias(
        &mut self,
        record_var: WithRecordVarId,
        field: FieldId,
        span: Span,
    ) -> AnalysisResult<WithFieldAliasId> {
        // There may be a better way to do this
        let &DefPoint::UserDef { name, kind: DefKind::Field { r#type, .. }, .. } =
            self.get_def(field.into())
        else {
            unreachable!()
        };
        self.insert(name, DefKind::WithFieldAlias { record_var, field, r#type }, span)
            .map(WithFieldAliasId)
    }

    fn insert_enum_member(
        &mut self,
        name: UnspanIdent,
        span: Span,
        r#type: TypeId,
        ordinal: i64,
    ) -> AnalysisResult<EnumMemberId> {
        self.insert(name, DefKind::EnumMember { r#type, ordinal }, span).map(EnumMemberId)
    }

    pub fn create_param(
        &mut self,
        name: UnspanIdent,
        span: Span,
        kind: ParamKind,
        routine: DefId,
    ) -> ParamId {
        let id = self.create(name, DefKind::Param { kind, routine }, span);
        ParamId(id)
    }

    pub fn create_conform_array_bound(
        &mut self,
        name: UnspanIdent,
        span: Span,
        r#type: OrdinalTypeId,
        routine: DefId,
    ) -> ConformArrayBoundId {
        let id = self.create(name, DefKind::ConformArrayBound { r#type, routine }, span);
        ConformArrayBoundId(id)
    }

    fn insert(&mut self, name: UnspanIdent, kind: DefKind, span: Span) -> AnalysisResult<usize> {
        self.check_dup(name, span)?;
        let id = self.create(name, kind, span);
        self.curr_scope_mut().idents.insert(name, DefId(id));
        Ok(id)
    }

    /// Checks whether a defining-point of the same name already exists in the current scope
    /// (enclosing scopes are fine).
    fn check_dup(&self, name: UnspanIdent, span: Span) -> AnalysisResult<()> {
        // Per 6.2.2.75, two defining-points in the same region/scope may not have the same name
        if let Some(&def) = self.curr_scope().idents.get(&name) {
            Err(AnalysisError::DuplicateDecl { name, existing: def, duplicate: span })
        } else {
            Ok(())
        }
    }

    fn create(&mut self, name: UnspanIdent, kind: DefKind, span: Span) -> usize {
        self.defs.push(DefPoint::UserDef { name, kind, span });
        self.defs.len() - 1
    }

    pub fn insert_label(&mut self, label: Spanned<u16>) -> AnalysisResult<()> {
        if let Some(&existing) = self.curr_scope().labels.get(&label.node) {
            Err(AnalysisError::DuplicateLabel {
                label: label.node,
                existing,
                duplicate: label.span,
            })
        } else {
            self.curr_scope_mut().labels.insert(label.node, label.span);
            Ok(())
        }
    }

    pub fn lookup(&self, name: UnspanIdent, at: Span) -> AnalysisResult<DefId> {
        self.scopes
            .iter()
            .rev()
            .find_map(|scope| scope.idents.get(&name))
            .ok_or(AnalysisError::Unbound { name, at })
            .cloned()
    }

    pub fn lookup_label(&self, label: u16, at: Span) -> AnalysisResult<Span> {
        self.scopes
            .iter()
            .rev()
            .find_map(|scope| scope.labels.get(&label).cloned())
            .ok_or(AnalysisError::MissingLabel { label, at })
    }

    pub fn lookup_type(&self, name: UnspanIdent, span: Span) -> AnalysisResult<TypeId> {
        self.lookup(name, span).and_then(|def_id| match &self.defs[def_id.0] {
            DefPoint::BuiltinType(bt) => Ok(self.builtin_type(*bt)),
            DefPoint::UserDef { kind: DefKind::Type(r#type), .. } => Ok(*r#type),
            _ => Err(AnalysisError::MismatchDef { got: def_id, expected: "type", origin: span }),
        })
    }

    pub fn lookup_const(
        &self,
        name: UnspanIdent,
        span: Span,
    ) -> AnalysisResult<(TypeId, Constant)> {
        self.lookup(name, span).and_then(|def_id| match &self.defs[def_id.0] {
            DefPoint::BuiltinConst(bc) => Ok(self.builtin_const(*bc)),
            DefPoint::UserDef { kind: DefKind::Const { r#type, value }, .. } => {
                Ok((*r#type, *value))
            }
            _ => {
                Err(AnalysisError::MismatchDef { got: def_id, expected: "constant", origin: span })
            }
        })
    }

    /// Only supports user-defined variables (fine as it's only used for for-statements afaict)
    pub fn lookup_var(&self, name: UnspanIdent, span: Span) -> AnalysisResult<(DefId, TypeId)> {
        self.lookup(name, span).and_then(|def| match self.defs[def.0] {
            DefPoint::UserDef { kind: DefKind::Var(r#type), .. } => Ok((def, r#type)),
            _ => Err(AnalysisError::MismatchDef { got: def, expected: "variable", origin: span }),
        })
    }

    pub fn builtin_var(&self, bv: BuiltinVar) -> TypeId {
        match bv {
            BuiltinVar::Input => self.text,
            BuiltinVar::Output => self.text,
        }
    }

    pub fn builtin_const(&self, bc: BuiltinConst) -> (TypeId, Constant) {
        let ty = self.builtin_type(bc.get_type());
        let cnst = match bc {
            BuiltinConst::True => Constant::Bool(true),
            BuiltinConst::False => Constant::Bool(false),
            BuiltinConst::Maxint => Constant::Int(i64::MAX),
        };

        (ty, cnst)
    }

    pub fn builtin_type(&self, bt: BuiltinType) -> TypeId {
        match bt {
            BuiltinType::Integer => self.integer.into(),
            BuiltinType::Real => self.real,
            BuiltinType::Boolean => self.boolean.into(),
            BuiltinType::Char => self.char.into(),
            BuiltinType::Text => self.text,
        }
    }

    pub fn get_def_from_type(&self, r#type: TypeId) -> Option<&DefPoint> {
        self.defs.iter()
            .find(|def|
                matches!(def, DefPoint::UserDef { name, kind: DefKind::Type(ty), span } if *ty == r#type )
            )
    }

    /* This entire design feels icky (duplicate checks everywhere), but in the optimiser we trust */

    #[inline]
    pub fn as_func(&self, def: DefId) -> FuncId {
        if let DefPoint::UserDef { kind: DefKind::Func(_), .. } = self.defs[def.0] {
            FuncId(def.0)
        } else {
            unreachable!()
        }
    }

    #[inline]
    pub fn as_proc(&self, def: DefId) -> ProcId {
        if let DefPoint::UserDef { kind: DefKind::Proc(_), .. } = self.defs[def.0] {
            ProcId(def.0)
        } else {
            unreachable!()
        }
    }

    #[inline]
    pub fn as_field(&self, def: DefId) -> FieldId {
        if let DefPoint::UserDef { kind: DefKind::Field { .. }, .. } = self.defs[def.0] {
            FieldId(def.0)
        } else {
            unreachable!()
        }
    }

    #[inline]
    pub fn as_with_record_var(&self, def: DefId) -> WithRecordVarId {
        if let DefPoint::WithRecordVar { .. } = self.defs[def.0] {
            WithRecordVarId(def.0)
        } else {
            unreachable!()
        }
    }

    #[inline]
    pub fn as_with_field_alias(&self, def: DefId) -> WithFieldAliasId {
        if let DefPoint::UserDef { kind: DefKind::WithFieldAlias { .. }, .. } = self.defs[def.0] {
            WithFieldAliasId(def.0)
        } else {
            unreachable!()
        }
    }

    #[inline]
    pub fn as_enum_member(&self, def: DefId) -> EnumMemberId {
        if let DefPoint::UserDef { kind: DefKind::EnumMember { .. }, .. } = self.defs[def.0] {
            EnumMemberId(def.0)
        } else {
            unreachable!()
        }
    }

    #[inline]
    pub fn as_const_def(&self, def: DefId) -> ConstDefId {
        if let DefPoint::UserDef { kind: DefKind::Const { .. }, .. } = self.defs[def.0] {
            ConstDefId(def.0)
        } else {
            unreachable!()
        }
    }

    #[inline]
    pub fn as_param(&self, def: DefId) -> ParamId {
        if let DefPoint::UserDef { kind: DefKind::Param { .. }, .. } = self.defs[def.0] {
            ParamId(def.0)
        } else {
            unreachable!()
        }
    }

    #[inline]
    pub fn as_conform_array_bound(&self, def: DefId) -> ConformArrayBoundId {
        if let DefPoint::UserDef { kind: DefKind::ConformArrayBound { .. }, .. } = self.defs[def.0]
        {
            ConformArrayBoundId(def.0)
        } else {
            unreachable!()
        }
    }

    /* Just too tempting to inline all of these 😭 */

    #[inline]
    pub fn enter_scope(&mut self) {
        self.scopes.push(Scope::default())
    }

    #[inline]
    pub fn exit_scope(&mut self) {
        self.scopes.pop();
    }

    #[inline]
    pub fn curr_scope(&self) -> &Scope {
        self.scopes.last().expect("Expected at least one scope")
    }

    #[inline]
    pub fn curr_scope_mut(&mut self) -> &mut Scope {
        self.scopes.last_mut().expect("Expected at least one scope")
    }

    #[inline]
    pub fn get_def(&self, def: DefId) -> &DefPoint {
        &self.defs[def.0]
    }

    /// Get the name of a definition.
    ///
    /// # Panics
    ///
    /// * Will panic if given a `def` which is not `UserDef`
    pub fn get_def_name(&self, def: DefId) -> UnspanIdent {
        match self.defs[def.0] {
            DefPoint::UserDef { name, .. } => name,
            _ => unreachable!(),
        }
    }

    #[inline]
    pub fn get_def_mut(&mut self, def: DefId) -> &mut DefPoint {
        &mut self.defs[def.0]
    }

    #[inline]
    pub fn get_type(&self, r#type: TypeId) -> &TypeKind {
        &self.types[r#type.0]
    }

    #[inline]
    pub fn get_type_name(&self, r#type: TypeId) -> Option<UnspanIdent> {
        self.type_names.get(&r#type).cloned()
    }

    #[inline]
    pub fn get_or_intern_string(&mut self, s: impl AsRef<str>) -> StringId {
        StringId(self.strings.get_or_intern(s))
    }

    #[inline]
    pub fn get_string(&self, s: StringId) -> &str {
        self.strings.resolve(&s.0)
    }

    #[inline]
    pub fn iter_strings(&self) -> impl Iterator<Item = (StringId, &str)> {
        self.strings.iter().map(|(k, s)| (StringId(k), s))
    }

    pub fn dump(&self, rodeo: &Rodeo) {
        for (depth, scope) in self.scopes.iter().enumerate().skip(1) {
            println!("\nScope #{depth}:");
            for (name, def) in &scope.idents {
                println!("    {:?}: {:?}", rodeo.resolve(name), self.defs[def.0]);
            }
        }
    }
}
