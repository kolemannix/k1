use std::fmt::{Display, Formatter};
use std::hash::Hasher;

use crate::typer::scopes::*;

use crate::parse::{ParsedId, StringId, TypeMemberAccessKind};

use crate::{impl_copy_if_small, nz_u32_id, typer::*};

nz_u32_id!(TypeId);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Layout {
    pub size: u32,
    pub align: u32,
}

impl Layout {
    pub fn from_rust_type<T>() -> Layout {
        let size = std::mem::size_of::<T>() as u32;
        let align = std::mem::align_of::<T>() as u32;
        Layout { size, align }
    }

    pub fn strided(&self) -> Layout {
        Layout { size: self.stride(), align: self.align }
    }

    pub fn from_scalar_bits(bits: u32) -> Layout {
        Layout { size: bits / 8, align: bits / 8 }
    }
    pub const ZERO_SIZED: Layout = Layout { size: 0, align: 1 };

    pub fn stride(&self) -> u32 {
        self.size.next_multiple_of(self.align)
    }

    pub fn offset_at_index(&self, index: usize) -> usize {
        self.stride() as usize * index
    }

    pub fn append_to_aggregate(&mut self, layout: Layout) -> u32 {
        debug_assert_ne!(layout.align, 0);
        let offset = self.size;
        let new_field_start = offset.next_multiple_of(layout.align);
        if cfg!(debug_assertions) {
            let padding = new_field_start - offset;
            if padding != 0 {
                debug!("Aggregate padding: {padding}");
            }
        };
        let new_end = new_field_start + layout.stride();
        let new_align = std::cmp::max(self.align, layout.align);
        self.size = new_end;
        self.align = new_align;
        new_field_start
    }

    pub fn append_to_aggregate_packed(&mut self, layout: Layout) -> u32 {
        let offset = self.size;
        self.size = offset + layout.stride();
        offset
    }

    pub fn size_bits(&self) -> u64 {
        self.size as u64 * 8
    }

    pub fn align_bits(&self) -> u32 {
        self.align * 8
    }

    pub fn array_me(&self, len: usize) -> Layout {
        let element_size_padded = self.stride();
        let array_size = element_size_padded * (len as u32);
        Layout { size: array_size, align: self.align }
    }

    /// Vectors get natural (total-size) alignment, matching the C ABI for
    /// __m128/__m256/__m512; the typer guarantees size is a power of two <= 64,
    /// and bc VM frames are 64-aligned to honor this
    pub fn vector_me(&self, len: usize) -> Layout {
        let vector_size = self.stride() * (len as u32);
        debug_assert!(vector_size.is_power_of_two() && vector_size <= 64);
        Layout { size: vector_size, align: vector_size }
    }
}

impl Display for Layout {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        write!(f, "Layout {{ size {}, align {} }}", self.size, self.align)
    }
}

#[derive(Clone)]
pub struct StructTypeField {
    pub name: StringId,
    pub type_id: TypeId,
    pub annotations: MSlice<StaticValueId, TypedProgram>,
    pub span: Span,
}
impl_copy_if_small!(24, StructTypeField);

#[derive(Clone, Copy)]
pub struct GenericInstanceInfo {
    pub generic_parent: TypeId,
    pub type_args: TypeSliceId,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum LoopType {
    Loop,
    While,
}

nz_u32_id!(TypeDefnId);

#[derive(Clone, PartialEq, Eq)]
// TODO: For speed, these can just be stored by ast_id. store ast_id instead of defn_info on every type,
// then look it up
// they're not small
pub struct TypeDefnInfo {
    pub name: StringId,
    pub namespace_id: NamespaceId,
    pub ast_id: ParsedId,
}
impl_copy_if_small!(16, TypeDefnInfo);

impl std::hash::Hash for TypeDefnInfo {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.name.hash(state);
        self.namespace_id.hash(state);
    }
}

crate::tag_enum! {
    #[derive(Clone, Copy, Hash, PartialEq, Eq)]
    pub enum RecordKind {
        Struct,
        Union,
        Packed,
    }
}

impl RecordKind {
    pub fn kind_name(&self) -> &'static str {
        match self {
            RecordKind::Struct => "struct",
            RecordKind::Union => "union",
            RecordKind::Packed => "packed",
        }
    }
}

#[derive(Clone, Copy)]
pub struct StructType {
    pub fields: MSlice<StructTypeField, TypedProgram>,
    pub record_kind: RecordKind,
}

impl StructType {
    pub fn find_field(
        &self,
        m: &kmem::Mem<TypedProgram>,
        field_name: StringId,
    ) -> Option<(usize, &StructTypeField)> {
        m.getn(self.fields).iter().enumerate().find(|(_, field)| field.name == field_name)
    }
}

pub const OPT_NONE_VARIANT_INDEX: usize = 0;
pub const OPT_SOME_VARIANT_INDEX: usize = 1;

pub const EMPTY_TYPE_ID: TypeId = TypeId(NonZeroU32::new(1).unwrap());
pub const U8_TYPE_ID: TypeId = TypeId(NonZeroU32::new(2).unwrap());
pub const U16_TYPE_ID: TypeId = TypeId(NonZeroU32::new(3).unwrap());
pub const U32_TYPE_ID: TypeId = TypeId(NonZeroU32::new(4).unwrap());
pub const U64_TYPE_ID: TypeId = TypeId(NonZeroU32::new(5).unwrap());
pub const I8_TYPE_ID: TypeId = TypeId(NonZeroU32::new(6).unwrap());
pub const I16_TYPE_ID: TypeId = TypeId(NonZeroU32::new(7).unwrap());
pub const I32_TYPE_ID: TypeId = TypeId(NonZeroU32::new(8).unwrap());
pub const I64_TYPE_ID: TypeId = TypeId(NonZeroU32::new(9).unwrap());
pub const SIZE_TYPE_ID: TypeId = I64_TYPE_ID;

pub const CHAR_TYPE_ID: TypeId = TypeId(NonZeroU32::new(10).unwrap());
pub const BOOL_TYPE_ID: TypeId = TypeId(NonZeroU32::new(11).unwrap());
pub const NEVER_TYPE_ID: TypeId = TypeId(NonZeroU32::new(12).unwrap());
pub const POINTER_TYPE_ID: TypeId = TypeId(NonZeroU32::new(13).unwrap());
pub const F32_TYPE_ID: TypeId = TypeId(NonZeroU32::new(14).unwrap());
pub const F64_TYPE_ID: TypeId = TypeId(NonZeroU32::new(15).unwrap());

#[derive(Clone)]
pub struct TypeParameter {
    pub name: StringId,
    pub static_constraint: Option<TypeId>,
    pub predicate_functions: MSlice<QIdent, TypedProgram>,
    pub scope_id: ScopeId,
    pub span: Span,
}
impl_copy_if_small!(28, TypeParameter);

#[derive(Clone, Copy)]
pub struct FunctionTypeParameter {
    pub name: StringId,
    pub scope_id: ScopeId,
    pub span: Span,
    pub function_type: TypeId,
}

#[derive(Clone, Copy)]
pub struct InferenceHoleType {
    pub index: u32,
    pub static_type: Option<TypeId>,
}

#[derive(Clone, Copy)]
pub struct ReferenceType {
    pub inner_type: TypeId,
}

#[derive(Clone)]
pub struct ArrayType {
    pub element_type: TypeId,
    pub size_type: TypeId,
}
impl_copy_if_small!(8, ArrayType);

#[derive(Clone, Copy)]
pub struct TypedSumVariant {
    pub name: StringId,
    pub index: u32,
    pub payload: Option<TypeId>,
    pub tag_value: TypedIntValue,
    pub is_null: bool,
    pub annotations: MSlice<StaticValueId, TypedProgram>,
    pub name_span: Span,
}

#[derive(Clone, Copy)]
pub struct EitherVariantPart {
    pub name: StringId,
    pub name_span: Span,
    pub payload: Option<TypeId>,
    pub tag: Option<TypedIntValue>,
    pub is_null: bool,
    pub annotations: MSlice<StaticValueId, TypedProgram>,
}

#[derive(Clone, Copy)]
pub struct NichedSum {
    pub null_variant: TypedSumVariant,
    pub pointer_variant: TypedSumVariant,
}

#[derive(Clone, Copy)]
pub struct SumType {
    pub variants: MSlice<TypedSumVariant, TypedProgram>,
    pub tag_type: IntegerType,
}

#[derive(Copy, Clone)]
pub struct ScalarEnumValue {
    pub name: StringId,
    pub int_value: TypedIntValue,
    pub annotations: MSlice<StaticValueId, TypedProgram>,
    pub name_span: Span,
}

#[derive(Copy, Clone)]
pub struct ScalarEnumType {
    pub member_values: MSlice<ScalarEnumValue, TypedProgram>,
    pub int_type: IntegerType,
    pub partial: bool,
}

#[derive(Clone, Copy)]
pub struct GenericType {
    pub params: TypeIdSlice,
    pub inner: TypeId,
}

crate::tag_enum! {
    #[derive(Clone, Copy, PartialEq, Eq)]
    pub enum IntegerType {
        U8 = 0,
        U16 = 1,
        U32 = 2,
        U64 = 3,
        I8 = 4,
        I16 = 5,
        I32 = 6,
        I64 = 7,
    }
}

impl Display for IntegerType {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::U8 => write!(f, "u8"),
            Self::U16 => write!(f, "u16"),
            Self::U32 => write!(f, "u32"),
            Self::U64 => write!(f, "u64"),
            Self::I8 => write!(f, "i8"),
            Self::I16 => write!(f, "i16"),
            Self::I32 => write!(f, "i32"),
            Self::I64 => write!(f, "i64"),
        }
    }
}

impl IntegerType {
    pub fn type_id(&self) -> TypeId {
        match self {
            Self::U8 => U8_TYPE_ID,
            Self::U16 => U16_TYPE_ID,
            Self::U32 => U32_TYPE_ID,
            Self::U64 => U64_TYPE_ID,
            Self::I8 => I8_TYPE_ID,
            Self::I16 => I16_TYPE_ID,
            Self::I32 => I32_TYPE_ID,
            Self::I64 => I64_TYPE_ID,
        }
    }

    pub fn width(&self) -> NumericWidth {
        match self {
            Self::U8 | Self::I8 => NumericWidth::B8,
            Self::U16 | Self::I16 => NumericWidth::B16,
            Self::U32 | Self::I32 => NumericWidth::B32,
            Self::U64 | Self::I64 => NumericWidth::B64,
        }
    }

    pub fn sign_flipped(&self) -> IntegerType {
        match self {
            Self::U8 => Self::I8,
            Self::U16 => Self::I16,
            Self::U32 => Self::I32,
            Self::U64 => Self::I64,
            Self::I8 => Self::U8,
            Self::I16 => Self::U16,
            Self::I32 => Self::U32,
            Self::I64 => Self::U64,
        }
    }

    pub fn is_signed(&self) -> bool {
        match self {
            Self::U8 | Self::U16 | Self::U32 | Self::U64 => false,
            Self::I8 | Self::I16 | Self::I32 | Self::I64 => true,
        }
    }

    pub fn zero(&self) -> TypedIntValue {
        match self {
            IntegerType::U8 => TypedIntValue::U8(0),
            IntegerType::U16 => TypedIntValue::U16(0),
            IntegerType::U32 => TypedIntValue::U32(0),
            IntegerType::U64 => TypedIntValue::U64(0),
            IntegerType::I8 => TypedIntValue::I8(0),
            IntegerType::I16 => TypedIntValue::I16(0),
            IntegerType::I32 => TypedIntValue::I32(0),
            IntegerType::I64 => TypedIntValue::I64(0),
        }
    }

    pub fn get_scalar_type(&self) -> ScalarType {
        match self {
            IntegerType::U8 | IntegerType::I8 => ScalarType::I8,
            IntegerType::U16 | IntegerType::I16 => ScalarType::I16,
            IntegerType::U32 | IntegerType::I32 => ScalarType::I32,
            IntegerType::U64 | IntegerType::I64 => ScalarType::I64,
        }
    }
}

crate::tag_enum! {
    #[derive(Clone, Copy, PartialEq, Eq)]
    pub enum FloatType {
        F32 = 0,
        F64 = 1,
    }
}
impl FloatType {
    pub fn get_scalar_type(&self) -> ScalarType {
        match self {
            FloatType::F32 => ScalarType::F32,
            FloatType::F64 => ScalarType::F64,
        }
    }

    pub fn zero(&self) -> TypedFloatValue {
        match self {
            FloatType::F32 => TypedFloatValue::F32(0.0),
            FloatType::F64 => TypedFloatValue::F64(0.0),
        }
    }

    pub fn width(&self) -> NumericWidth {
        match self {
            FloatType::F32 => NumericWidth::B32,
            FloatType::F64 => NumericWidth::B64,
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct FnParamType {
    pub type_id: TypeId,
    pub kind: FnParamKind,
}

impl FnParamType {
    pub fn get_context_param_count(params: &[FnParamType]) -> usize {
        params.iter().position(|p| p.kind != FnParamKind::Context).unwrap_or(params.len())
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum FnParamKind {
    Plain,
    Context,
    MacroCode,
    MacroTokens,
}

#[derive(Copy, Clone, PartialEq, Eq)]
pub enum AbiMode {
    Internal,
    Native,
}

#[derive(Clone)]
pub struct FunctionType {
    pub physical_params: MSlice<FnParamType, TypedProgram>,
    pub return_type: TypeId,
    pub is_lambda: bool,
}
impl_copy_if_small!(16, FunctionType);

impl FunctionType {
    pub fn logical_params(&self) -> MSlice<FnParamType, TypedProgram> {
        if self.is_lambda { self.physical_params.skip(1) } else { self.physical_params }
    }
}

nz_u32_id!(LambdaTypeId);

#[derive(Clone, Copy)]
pub struct LambdaType {
    pub function_type: TypeId,
    pub env_type: TypeId,
    pub parsed_id: ParsedId,
    pub function_id: FunctionId,
    // This kinda crosses the streams; its a value expression in a type, but
    // that's because a lambda's environment is basically values baked into a function
    // Its almost like a comptime-known value, aka the type 5
    // This expression must be run from the spot the lambda is defined; the env
    // struct by value is the lambda's entire runtime value.
    pub environment_struct: TypedExprId,
}

#[derive(Clone, Copy)]
pub struct LambdaObjectType {
    pub function_type: TypeId,
    pub struct_representation: TypeId,
}

/// `dyn[some-ability[args...]]`: an ability erased to an inline table.
/// Ability-side arguments are baked into the specialized ability id;
/// impl-side arguments are stored here.
#[derive(Clone, Copy)]
pub struct AbilityObjectType {
    pub signature: TypedAbilitySignature,
    pub struct_representation: TypeId,
}

#[derive(Clone, Copy)]
pub enum BuiltinMemberKind {
    Field(TypeId),
    TagEnum,
    Method(TypeId),
    ToTarget,
    ToDyn(Option<TypeId>),
}

#[derive(Clone, Copy)]
pub enum TypeMemberKind {
    Type(TypeId),
    TagEnum,
}

#[derive(Clone, Copy)]
pub struct StaticValueType {
    pub family_type_id: TypeId,
    pub value_id: Option<StaticValueId>,
}

#[derive(Clone, Copy)]
pub struct FunctionPointerType {
    pub function_type_id: TypeId,
}

#[derive(Clone, Copy)]
pub struct FunctionIdReferenceType {
    pub function_id: FunctionId,
    pub function_type: TypeId,
}

#[derive(Clone, Copy)]
pub struct OpaqueType {
    pub size: u32,
    pub align: u32,
}

impl OpaqueType {
    pub fn layout(&self) -> Layout {
        Layout { size: self.size, align: self.align }
    }
}

static_assert_size!(Type, 32);
#[derive(Clone, Copy)]
pub enum Type {
    Char,
    Bool,
    /// Our Pointer is a raw untyped pointer; we mostly have this type for expressing intent
    /// and because it allows us to treat it as a ptr in LLVM which
    /// allows for pointer-reasoning based optimizations
    Pointer,
    Integer(IntegerType),
    Float(FloatType),
    Enum(ScalarEnumType),
    Reference(ReferenceType),
    Array(ArrayType),
    Vector(ArrayType),
    Struct(StructType),
    Sum(SumType),
    Opaque(OpaqueType),

    /// An uninhabited type; used to indicate divergent control flow
    Never,
    Function(FunctionType),
    /// Function pointers deserve to be represented differently than just a Reference to a function type
    /// Otherwise, function pointers become a special case of references almost
    /// everywhere, since they can't be de-referenced and don't point to a physical k1 type
    FunctionPointer(FunctionPointerType),
    FunctionIdReference(FunctionIdReferenceType),
    Lambda(LambdaTypeId),
    LambdaObject(LambdaObjectType),
    AbilityObject(AbilityObjectType),

    StaticValue(StaticValueType),

    // Not-so-physical types
    Generic(GenericType),
    #[allow(clippy::enum_variant_names)]
    TypeParameter(TypeParameter),
    FunctionTypeParameter(FunctionTypeParameter),
    InferenceHole(InferenceHoleType),
}

impl TypedProgram {
    fn type_eq(
        &self,
        t1: &Type,
        t2: &Type,
        defn1: Option<&TypeDefnInfo>,
        defn2: Option<&TypeDefnInfo>,
    ) -> bool {
        match (t1, t2) {
            (Type::Char, Type::Char) => true,
            (Type::Integer(int1), Type::Integer(int2)) => int1 == int2,
            (Type::Enum(se1), Type::Enum(se2)) => {
                if defn1 != defn2 {
                    return false;
                }
                if se1.partial != se2.partial
                    || se1.int_type != se2.int_type
                    || se1.member_values.len() != se2.member_values.len()
                {
                    return false;
                }
                for (v1, v2) in
                    self.mem.getn(se1.member_values).iter().zip(self.mem.getn(se2.member_values))
                {
                    let mismatch = v1.name != v2.name
                        || v1.int_value != v2.int_value
                        || self.mem.getn(v1.annotations) != self.mem.getn(v2.annotations);
                    if mismatch {
                        return false;
                    }
                }
                true
            }
            (Type::Float(f1), Type::Float(f2)) => f1 == f2,
            (Type::Bool, Type::Bool) => true,
            (Type::Pointer, Type::Pointer) => true,
            (Type::Struct(s1), Type::Struct(s2)) => {
                if defn1 != defn2 {
                    return false;
                }
                if s1.record_kind != s2.record_kind {
                    return false;
                }
                if s1.fields.len() != s2.fields.len() {
                    return false;
                }
                for (f1, f2) in self.mem.getn(s1.fields).iter().zip(self.mem.getn(s2.fields)) {
                    let mismatch = f1.name != f2.name
                        || f1.type_id != f2.type_id
                        || self.mem.getn(f1.annotations) != self.mem.getn(f2.annotations);
                    if mismatch {
                        return false;
                    }
                }
                true
            }
            (Type::Reference(r1), Type::Reference(r2)) => r1.inner_type == r2.inner_type,
            (Type::Array(a1), Type::Array(a2)) | (Type::Vector(a1), Type::Vector(a2)) => {
                a1.element_type == a2.element_type && a1.size_type == a2.size_type
            }
            (Type::TypeParameter(t1), Type::TypeParameter(t2)) => {
                t1.name == t2.name && t1.scope_id == t2.scope_id
            }
            (Type::FunctionTypeParameter(ftp1), Type::FunctionTypeParameter(ftp2)) => {
                ftp1.name == ftp2.name
                    && ftp1.scope_id == ftp2.scope_id
                    && ftp1.function_type == ftp2.function_type
            }
            (Type::InferenceHole(h1), Type::InferenceHole(h2)) => {
                h1.index == h2.index && h1.static_type == h2.static_type
            }
            (Type::Sum(e1), Type::Sum(e2)) => {
                if defn1 != defn2 {
                    return false;
                }
                if e1.tag_type != e2.tag_type || e1.variants.len() != e2.variants.len() {
                    return false;
                }
                for (v1, v2) in self.mem.getn(e1.variants).iter().zip(self.mem.getn(e2.variants)) {
                    let mismatch = v1.name != v2.name
                        || v1.payload != v2.payload
                        || v1.tag_value != v2.tag_value
                        || v1.is_null != v2.is_null
                        || self.mem.getn(v1.annotations) != self.mem.getn(v2.annotations);
                    if mismatch {
                        return false;
                    }
                }
                true
            }
            (Type::Opaque(o1), Type::Opaque(o2)) => {
                if defn1 != defn2 {
                    return false;
                }

                o1.size == o2.size && o1.align == o2.align
            }
            (Type::Never, Type::Never) => true,
            (Type::Function(f1), Type::Function(f2)) => {
                f1.return_type == f2.return_type
                    && f1.is_lambda == f2.is_lambda
                    && self.mem.getn(f1.physical_params) == self.mem.getn(f2.physical_params)
            }
            (Type::FunctionPointer(fp1), Type::FunctionPointer(fp2)) => {
                fp1.function_type_id == fp2.function_type_id
            }
            (Type::FunctionIdReference(fr1), Type::FunctionIdReference(fr2)) => {
                fr1.function_id == fr2.function_id && fr1.function_type == fr2.function_type
            }
            (Type::Lambda(lt1_id), Type::Lambda(lt2_id)) => {
                if *lt1_id == *lt2_id {
                    true
                } else {
                    let lt1 = self.lambda_types.get(*lt1_id);
                    let lt2 = self.lambda_types.get(*lt2_id);
                    // The function type is key here so that we _dont_ equate 'inference artifact' lambdas
                    // with real ones: '0 -> '1 vs int -> bool
                    lt1.function_id == lt2.function_id
                        && lt1.function_type == lt2.function_type
                        && lt1.parsed_id == lt2.parsed_id
                }
            }
            // dyn objects are interned by content: every mention of dyn[fn(t) -> u] or
            // dyn[a[x = t]] must be the same type
            (Type::LambdaObject(lo1), Type::LambdaObject(lo2)) => {
                lo1.function_type == lo2.function_type
            }
            (Type::AbilityObject(ao1), Type::AbilityObject(ao2)) => ao1.signature == ao2.signature,
            (Type::StaticValue(vt1), Type::StaticValue(vt2)) => {
                vt1.family_type_id == vt2.family_type_id && vt1.value_id == vt2.value_id
            }
            (t1, t2) => {
                if t1.kind_name() == t2.kind_name() {
                    panic!("Missing handling for kind in type_eq: {}", t1.kind_name())
                };
                false
            }
        }
    }

    fn hash_type(
        mem: &kmem::Mem<TypedProgram>,
        lambda_types: &VPool<LambdaType, LambdaTypeId>,
        typ: &Type,
        defn: Option<TypeDefnInfo>,
    ) -> u64 {
        use std::hash::Hash;
        use std::mem::discriminant;

        let mut hasher = fxhash::FxHasher::default();
        let state = &mut hasher;

        discriminant(typ).hash(state);
        match typ {
            Type::Char => {}
            Type::Integer(int) => discriminant(int).hash(state),
            Type::Enum(se) => {
                defn.hash(state);
                se.partial.hash(state);
                discriminant(&se.int_type).hash(state);
                se.member_values.len().hash(state);
                for m in mem.getn(se.member_values) {
                    m.name.hash(state);
                    m.int_value.to_zext_bits().hash(state);
                    mem.getn(m.annotations).hash(state);
                }
            }
            Type::Bool => {}
            Type::Struct(s) => {
                defn.hash(state);
                s.record_kind.hash(state);
                s.fields.len().hash(state);
                for f in mem.getn(s.fields) {
                    f.name.hash(state);
                    f.type_id.hash(state);
                    mem.getn(f.annotations).hash(state);
                }
            }
            Type::Reference(r) => {
                r.inner_type.hash(state);
            }
            Type::TypeParameter(t_param) => {
                t_param.name.hash(state);
                t_param.scope_id.hash(state);
            }
            Type::FunctionTypeParameter(ftp) => {
                ftp.name.hash(state);
                ftp.scope_id.hash(state);
                ftp.function_type.hash(state);
            }
            Type::InferenceHole(hole) => {
                hole.index.hash(state);
                hole.static_type.hash(state);
            }
            Type::Sum(e) => {
                defn.hash(state);
                discriminant(&e.tag_type).hash(state);
                e.variants.len().hash(state);
                for v in mem.getn(e.variants) {
                    v.name.hash(state);
                    v.payload.hash(state);
                    v.tag_value.to_zext_bits().hash(state);
                    v.is_null.hash(state);
                    mem.getn(v.annotations).hash(state);
                }
            }
            Type::Opaque(opaque) => {
                defn.hash(state);
                opaque.size.hash(state);
                opaque.align.hash(state);
            }
            Type::Function(fun) => {
                fun.return_type.hash(state);
                fun.is_lambda.hash(state);
                mem.getn(fun.physical_params).hash(state);
            }
            Type::FunctionPointer(fp) => fp.function_type_id.hash(state),
            Type::FunctionIdReference(fr) => {
                fr.function_id.hash(state);
                fr.function_type.hash(state);
            }
            Type::Lambda(lt_id) => {
                let lt = lambda_types.get(*lt_id);
                lt.parsed_id.hash(state);
                lt.function_type.hash(state);
                lt.function_id.hash(state);
            }
            Type::Float(ft) => discriminant(ft).hash(state),
            Type::Pointer => {}
            Type::Never => {}
            Type::Generic(_) => {
                unreachable!("{} is not deduped", typ.kind_name())
            }
            Type::LambdaObject(lo) => lo.function_type.hash(state),
            Type::AbilityObject(ao) => {
                ao.signature.specialized_ability_id.hash(state);
                ao.signature.impl_arguments.hash(state);
            }
            Type::StaticValue(svt) => {
                svt.family_type_id.hash(state);
                svt.value_id.hash(state)
            }
            Type::Array(arr) | Type::Vector(arr) => {
                arr.element_type.hash(state);
                arr.size_type.hash(state);
            }
        }
        state.finish()
    }

    pub fn get_type_layout_hash(&self, type_id: TypeId) -> u64 {
        let mut state = xxhash_rust::xxh3::Xxh3::new();
        state.update(crate::BUILD_ID.as_bytes());
        state.update(&self.plan.config.vector_abi_bytes(&self.plan.strings).to_ne_bytes());
        self.hash_type_layout(type_id, &mut FxHashMap::default(), &mut state);
        state.digest()
    }

    fn hash_type_layout(
        &self,
        type_id: TypeId,
        visited: &mut FxHashMap<TypeId, u32>,
        state: &mut xxhash_rust::xxh3::Xxh3,
    ) {
        use std::hash::Hash;
        use std::mem::discriminant;

        let visit_index = visited.len() as u32;
        if let Some(first_visit) = visited.get(&type_id) {
            first_visit.hash(state);
            return;
        }
        visit_index.hash(state);
        visited.insert(type_id, visit_index);

        // Type arguments
        if let Some(instance) = self.get_instance_info(type_id) {
            for arg in self.get_type_slice(instance.type_args) {
                self.hash_type_layout(*arg, visited, state);
            }
        }

        let typ = self.types.get(type_id);
        discriminant(typ).hash(state);
        match typ {
            Type::Char | Type::Bool | Type::Pointer | Type::Never => {}
            Type::Integer(int) => discriminant(int).hash(state),
            Type::Float(float) => discriminant(float).hash(state),
            Type::Enum(e) => {
                e.partial.hash(state);
                discriminant(&e.int_type).hash(state);
                e.member_values.len().hash(state);
                for member in self.mem.getn(e.member_values) {
                    self.ident_str(member.name).hash(state);
                    member.int_value.to_zext_bits().hash(state);
                }
            }
            Type::Struct(s) => {
                s.record_kind.hash(state);
                s.fields.len().hash(state);
                for field in self.mem.getn(s.fields) {
                    self.ident_str(field.name).hash(state);
                    self.hash_type_layout(field.type_id, visited, state);
                }
            }
            Type::Sum(sum) => {
                discriminant(&sum.tag_type).hash(state);
                sum.variants.len().hash(state);
                for variant in self.mem.getn(sum.variants) {
                    self.ident_str(variant.name).hash(state);
                    variant.tag_value.to_zext_bits().hash(state);
                    variant.is_null.hash(state);
                    variant.payload.is_some().hash(state);
                    if let Some(payload) = variant.payload {
                        self.hash_type_layout(payload, visited, state);
                    }
                }
            }
            Type::Opaque(opaque) => {
                opaque.size.hash(state);
                opaque.align.hash(state);
            }
            Type::Reference(r) => self.hash_type_layout(r.inner_type, visited, state),
            Type::Array(array) | Type::Vector(array) => {
                self.hash_type_layout(array.element_type, visited, state);
                self.hash_type_layout(array.size_type, visited, state);
            }
            Type::Function(function) => {
                function.is_lambda.hash(state);
                function.physical_params.len().hash(state);
                for param in self.mem.getn(function.physical_params) {
                    param.kind.hash(state);
                    self.hash_type_layout(param.type_id, visited, state);
                }
                self.hash_type_layout(function.return_type, visited, state);
            }
            Type::FunctionPointer(fp) => self.hash_type_layout(fp.function_type_id, visited, state),
            Type::FunctionIdReference(fr) => {
                self.make_function_qualified_name(fr.function_id).hash(state)
            }
            Type::Lambda(lambda_id) => {
                self.hash_type_layout(self.lambda_types.get(*lambda_id).env_type, visited, state)
            }
            Type::LambdaObject(lo) => {
                self.hash_type_layout(lo.struct_representation, visited, state)
            }
            Type::AbilityObject(ao) => {
                self.hash_type_layout(ao.struct_representation, visited, state);
            }
            Type::StaticValue(svt) => {
                self.hash_type_layout(svt.family_type_id, visited, state);
                let Some(value_id) = svt.value_id else { return };
                match self.get_type_id_from_value(self.static_values.get(value_id)) {
                    Some(type_id) => self.hash_type_layout(type_id, visited, state),
                    None => self.static_value_to_string(value_id).hash(state),
                }
            }
            Type::Generic(_)
            | Type::TypeParameter(_)
            | Type::FunctionTypeParameter(_)
            | Type::InferenceHole(_) => {
                self.ice(format!("layout hash of a {} type", typ.kind_name()), None)
            }
        }
    }
}

impl Type {
    fn is_deduped(&self) -> bool {
        !matches!(self, Type::Generic(_))
    }

    pub fn is_nominal_kind(&self) -> bool {
        matches!(self, Type::Struct(_) | Type::Sum(_) | Type::Enum(_) | Type::Opaque(_))
    }

    pub fn kind_name(&self) -> &'static str {
        match self {
            Type::Char => "char",
            Type::Integer(_) => "integer",
            Type::Float(_) => "float",
            Type::Bool => "bool",
            Type::Pointer => "pointer",
            Type::Struct(_) => "struct",
            Type::Reference(_) => "reference",
            Type::TypeParameter(_) => "param",
            Type::FunctionTypeParameter(_) => "ftp",
            Type::InferenceHole(_) => "hole",
            Type::Sum(_) => "sum",
            Type::Opaque(_) => "opaque",
            Type::Enum(_) => "enum",
            Type::Never => "never",
            Type::Generic(_) => "generic",
            Type::Function(_) => "function",
            Type::FunctionPointer(_) => "function_ptr",
            Type::FunctionIdReference(_) => "function_id_ref",
            Type::Lambda(_) => "lambda",
            Type::LambdaObject(_) => "lambdaobj",
            Type::AbilityObject(_) => "abilityobj",
            Type::StaticValue(_) => "value",
            Type::Array(_) => "array",
            Type::Vector(_) => "vector",
        }
    }

    pub fn as_reference(&self) -> Option<ReferenceType> {
        match self {
            Type::Reference(r) => Some(*r),
            _ => None,
        }
    }

    #[track_caller]
    pub fn expect_reference(&self) -> ReferenceType {
        match self {
            Type::Reference(r) => *r,
            _ => panic!("expect_reference called on: {}", self.kind_name()),
        }
    }

    pub fn as_function_pointer(&self) -> Option<FunctionPointerType> {
        match self {
            Type::FunctionPointer(fp) => Some(*fp),
            _ => None,
        }
    }

    pub fn as_function_id_reference(&self) -> Option<FunctionIdReferenceType> {
        match self {
            Type::FunctionIdReference(fr) => Some(*fr),
            _ => None,
        }
    }

    pub fn as_value_type(&self) -> Option<&StaticValueType> {
        match self {
            Type::StaticValue(v) => Some(v),
            _ => None,
        }
    }

    pub fn as_sum(&self) -> Option<&SumType> {
        match self {
            Type::Sum(sum) => Some(sum),
            _ => None,
        }
    }

    #[track_caller]
    pub fn expect_sum(&self) -> &SumType {
        match self {
            Type::Sum(sum) => sum,
            _ => panic!("expected sum on {}", self.kind_name()),
        }
    }

    pub fn as_struct(&self) -> Option<&StructType> {
        match self {
            Type::Struct(struc) => Some(struc),
            _ => None,
        }
    }

    #[track_caller]
    pub fn as_enum(&self) -> Option<&ScalarEnumType> {
        match self {
            Type::Enum(e) => Some(e),
            _ => None,
        }
    }

    #[track_caller]
    pub fn expect_enum(&self) -> &ScalarEnumType {
        match self {
            Type::Enum(e) => e,
            _ => panic!("expected enum on {}", self.kind_name()),
        }
    }

    #[track_caller]
    pub fn expect_struct(&self) -> &StructType {
        match self {
            Type::Struct(struc) => struc,
            _ => panic!("expect_struct called on: {}", self.kind_name()),
        }
    }

    #[track_caller]
    pub fn expect_generic(&self) -> &GenericType {
        match self {
            Type::Generic(g) => g,
            _ => panic!("expect_generic called on: {}", self.kind_name()),
        }
    }

    pub fn as_generic(&self) -> Option<&GenericType> {
        match self {
            Type::Generic(g) => Some(g),
            _ => None,
        }
    }

    pub fn as_integer(&self) -> Option<&IntegerType> {
        match self {
            Type::Integer(int) => Some(int),
            _ => None,
        }
    }

    pub fn as_float(&self) -> Option<&FloatType> {
        match self {
            Type::Float(float) => Some(float),
            _ => None,
        }
    }

    #[track_caller]
    pub fn expect_int_type(&self) -> IntegerType {
        match self {
            Type::Integer(int) => *int,
            Type::Enum(e) => e.int_type,
            Type::Char | Type::Bool => IntegerType::U8,
            _ => panic!("expect_int_type called on: {}", self.kind_name()),
        }
    }

    pub fn as_function(&self) -> Option<&FunctionType> {
        match self {
            Type::Function(f) => Some(f),
            _ => None,
        }
    }

    pub fn as_lambda(&self) -> Option<LambdaTypeId> {
        match self {
            Type::Lambda(l) => Some(*l),
            _ => None,
        }
    }
    pub fn as_ability_object(&self) -> Option<&AbilityObjectType> {
        match self {
            Type::AbilityObject(ao) => Some(ao),
            _ => None,
        }
    }
    pub fn as_lambda_object(&self) -> Option<&LambdaObjectType> {
        match self {
            Type::LambdaObject(co) => Some(co),
            _ => None,
        }
    }

    pub fn as_type_parameter(&self) -> Option<&TypeParameter> {
        match self {
            Type::TypeParameter(t) => Some(t),
            _ => None,
        }
    }

    pub fn as_function_type_parameter(&self) -> Option<&FunctionTypeParameter> {
        match self {
            Type::FunctionTypeParameter(ftp) => Some(ftp),
            _ => None,
        }
    }

    #[track_caller]
    pub fn expect_function(&self) -> &FunctionType {
        match self {
            Type::Function(f) => f,
            _ => panic!("expect_function called on: {}", self.kind_name()),
        }
    }

    pub(crate) fn as_array(&self) -> Option<ArrayType> {
        match self {
            Type::Array(arr) => Some(*arr),
            _ => None,
        }
    }
}

#[derive(Default, Clone, Copy)]
pub struct TypeInfo {
    pub inference_hole_count: u32,
    pub type_parameter_count: u32,
    pub unresolved_static_count: u32,
    pub is_zero_safe: bool,
    pub is_inhabited: bool,
}

impl TypeInfo {
    const EMPTY: TypeInfo = TypeInfo {
        inference_hole_count: 0,
        type_parameter_count: 0,
        unresolved_static_count: 0,
        is_zero_safe: true,
        is_inhabited: true,
    };

    pub fn type_param() -> TypeInfo {
        TypeInfo {
            inference_hole_count: 0,
            type_parameter_count: 1,
            unresolved_static_count: 0,
            is_zero_safe: true,
            is_inhabited: true,
        }
    }

    pub fn inference_hole() -> TypeInfo {
        TypeInfo {
            inference_hole_count: 1,
            type_parameter_count: 0,
            unresolved_static_count: 0,
            is_zero_safe: true,
            is_inhabited: true,
        }
    }

    pub fn is_abstract(&self) -> bool {
        self.inference_hole_count > 0
            || self.type_parameter_count > 0
            || self.unresolved_static_count > 0
    }

    fn add(self, other: &Self) -> Self {
        Self {
            inference_hole_count: self.inference_hole_count + other.inference_hole_count,
            type_parameter_count: self.type_parameter_count + other.type_parameter_count,
            unresolved_static_count: self.unresolved_static_count + other.unresolved_static_count,
            is_zero_safe: self.is_zero_safe && other.is_zero_safe,
            is_inhabited: self.is_inhabited && other.is_inhabited,
        }
    }
}

#[derive(Default, Clone, Copy)]
pub struct BuiltinTypes {
    pub empty: TypeId,
    pub bool: Option<TypeId>,
    pub char: Option<TypeId>,
    pub ptr: Option<TypeId>,
    pub buffer: Option<TypeId>,
    pub span: Option<TypeId>,
    pub list: Option<TypeId>,
    pub string: Option<TypeId>,
    pub opt: Option<TypeId>,
    pub code: Option<TypeId>,
    pub code_span: Option<TypeId>,
    pub code_token: Option<TypeId>,
    pub code_token_span: Option<TypeId>,
    pub code_builder: Option<TypeId>,
    pub source_location: Option<TypeId>,
    pub k1_module: Option<TypeId>,
    pub k1_setup_ctx: Option<TypeId>,
    pub k1_build_config: Option<TypeId>,
    pub k1_build_request: Option<TypeId>,
    pub k1_editor_settings: Option<TypeId>,
    pub ordering: Option<TypeId>,
    pub c_varargs: Option<TypeId>,
    pub types_layout: Option<TypeId>,
    pub types_type_schema: Option<TypeId>,
    pub types_type_info: Option<TypeId>,
    pub types_any: Option<TypeId>,
    pub types_impl_info: Option<TypeId>,
    pub types_int_kind: Option<TypeId>,
    pub types_int_value: Option<TypeId>,
    pub types_float_kind: Option<TypeId>,
    pub types_float_value: Option<TypeId>,
    pub types_type_id: Option<TypeId>,
}

impl BuiltinTypes {
    pub fn assert_complete(&self) {
        assert!(self.empty != TypeId::PENDING);
        debug_assert!(self.bool.is_some());
        debug_assert!(self.char.is_some());
        debug_assert!(self.ptr.is_some());
        debug_assert!(self.buffer.is_some());
        debug_assert!(self.span.is_some());
        debug_assert!(self.list.is_some());
        debug_assert!(self.string.is_some());
        debug_assert!(self.opt.is_some());
        debug_assert!(self.code.is_some());
        debug_assert!(self.code_span.is_some());
        debug_assert!(self.code_token.is_some());
        debug_assert!(self.code_token_span.is_some());
        debug_assert!(self.code_builder.is_some());
        debug_assert!(self.k1_module.is_some());
        debug_assert!(self.types_layout.is_some());
        debug_assert!(self.types_type_schema.is_some());
        debug_assert!(self.types_type_info.is_some());
        debug_assert!(self.types_any.is_some());
        debug_assert!(self.types_impl_info.is_some());
        debug_assert!(self.types_int_kind.is_some());
        debug_assert!(self.types_int_value.is_some());
        debug_assert!(self.types_float_kind.is_some());
        debug_assert!(self.types_float_value.is_some());
        debug_assert!(self.types_type_id.is_some());
        debug_assert!(self.c_varargs.is_some());
    }
    pub fn bool(&self) -> TypeId {
        self.bool.expect("bool builtin missing")
    }
    pub fn char(&self) -> TypeId {
        self.char.expect("char builtin missing")
    }
    pub fn ptr(&self) -> TypeId {
        self.ptr.expect("ptr builtin missing")
    }
    pub fn string(&self) -> TypeId {
        self.string.expect("string builtin missing")
    }
    pub fn buffer(&self) -> TypeId {
        self.buffer.expect("buffer builtin missing")
    }
    pub fn list(&self) -> TypeId {
        self.list.expect("list builtin missing")
    }
    pub fn span(&self) -> TypeId {
        self.span.expect("span builtin missing")
    }
    pub fn opt(&self) -> TypeId {
        self.opt.expect("opt builtin missing")
    }
    pub fn code(&self) -> TypeId {
        self.code.expect("code builtin missing")
    }
    pub fn code_span(&self) -> TypeId {
        self.code_span.expect("code-span builtin missing")
    }
    pub fn code_token(&self) -> TypeId {
        self.code_token.expect("code-token builtin missing")
    }
    pub fn code_token_span(&self) -> TypeId {
        self.code_token_span.expect("span[code-token] builtin missing")
    }
    pub fn code_builder(&self) -> TypeId {
        self.code_builder.expect("code-builder builtin missing")
    }
    pub fn type_id(&self) -> TypeId {
        self.types_type_id.expect("type-id builtin missing")
    }
    pub fn type_info(&self) -> TypeId {
        self.types_type_info.expect("type-info builtin missing")
    }
    pub fn any(&self) -> TypeId {
        self.types_any.expect("any builtin missing")
    }
    pub fn impl_info(&self) -> TypeId {
        self.types_impl_info.expect("impl-info builtin missing")
    }
    pub fn types_layout(&self) -> TypeId {
        self.types_layout.expect("layout builtin missing")
    }
}

crate::tag_enum! {
    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
    pub enum ScalarType {
        I8 = 1,
        I16 = 2,
        I32 = 3,
        I64 = 4,
        F32 = 5,
        F64 = 6,
        Pointer = 7,
    }
}

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub struct HomogeneousAggregate {
    pub element: ScalarType,
    pub lanes: u32,
    pub count: u32,
}

impl HomogeneousAggregate {
    pub fn base_size(&self) -> u32 {
        self.element.get_layout().size * self.lanes
    }
}

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum RegisterClass {
    Initial,
    Int,
    Float,
    Ptr,
}

impl RegisterClass {
    pub fn of_scalar(st: ScalarType) -> RegisterClass {
        match st {
            ScalarType::I8 | ScalarType::I16 | ScalarType::I32 | ScalarType::I64 => {
                RegisterClass::Int
            }
            ScalarType::F32 | ScalarType::F64 => RegisterClass::Float,
            ScalarType::Pointer => RegisterClass::Ptr,
        }
    }

    pub fn combine(&self, other: RegisterClass) -> RegisterClass {
        match (self, other) {
            (RegisterClass::Initial, _) => other,
            // A pointer eightbyte is a GPR just like Int, so this never changes
            // which register is used; preferring Ptr for union overlaps keeps
            // the pointer type (and thus provenance/capabilities) in the IR
            (RegisterClass::Ptr, _) | (_, RegisterClass::Ptr) => RegisterClass::Ptr,
            (RegisterClass::Int, RegisterClass::Int) => RegisterClass::Int,
            (RegisterClass::Float, RegisterClass::Float) => RegisterClass::Float,
            // Anything can go in a general purpose register like an int, but
            // only more specific things (floats, vectors) can go in
            // those special registers, so mixtures result in int
            _mix => RegisterClass::Int,
        }
    }
}

impl ScalarType {
    /// Position in `ALL`, for tables with one entry per scalar type
    pub const fn index(self) -> usize {
        self as usize - 1
    }

    pub fn is_word_int(&self) -> bool {
        *self == ScalarType::I64
    }

    pub fn is_int(&self) -> bool {
        matches!(self, ScalarType::I8 | ScalarType::I16 | ScalarType::I32 | ScalarType::I64)
    }

    pub fn is_float(&self) -> bool {
        matches!(self, ScalarType::F32 | ScalarType::F64)
    }

    pub fn get_layout(&self) -> Layout {
        Layout::from_scalar_bits(self.width_bits() as u32)
    }

    pub fn width(&self) -> NumericWidth {
        match self {
            ScalarType::I8 => NumericWidth::B8,
            ScalarType::I16 => NumericWidth::B16,
            ScalarType::I32 | ScalarType::F32 => NumericWidth::B32,
            ScalarType::I64 | ScalarType::F64 | ScalarType::Pointer => NumericWidth::B64,
        }
    }

    pub fn width_bits(&self) -> u8 {
        self.width().bits()
    }

    pub fn is_abi_extended(&self) -> bool {
        matches!(self.width(), NumericWidth::B8 | NumericWidth::B16)
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum PhysicalTypeResult {
    No,
    Yes(PhysicalType),
}

impl PhysicalTypeResult {
    pub fn unwrap(self) -> PhysicalType {
        match self {
            PhysicalTypeResult::No => panic!("Called unwrap on PhysicalTypeResult::No"),
            PhysicalTypeResult::Yes(pt) => pt,
        }
    }
}

#[repr(transparent)]
#[derive(PartialEq, Eq, Clone, Copy, Hash)]
pub struct PhysicalType(u32);

impl std::fmt::Debug for PhysicalType {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self.as_enum() {
            PhysicalTypeEnum::Scalar(scalar_type) => write!(f, "{}", scalar_type),
            PhysicalTypeEnum::Agg(agg_id) => write!(f, "{}", agg_id),
            PhysicalTypeEnum::Empty => f.write_str("{}"),
        }
    }
}

impl PhysicalType {
    pub const EMPTY: PhysicalType = PhysicalType(0);
    pub const PTR: PhysicalType = PhysicalType(ScalarType::Pointer as u32);

    pub(crate) const MIN_AGG_ID: u32 = 16;
    const NAMED_BIT: u32 = 1 << 31;
    const NAMED_TAG_SHIFT: u32 = 27;
    const NAMED_ID_MASK: u32 = (1 << Self::NAMED_TAG_SHIFT) - 1;

    /// Raw representation, for encoding into bytecode operands
    pub const fn to_u32(self) -> u32 {
        self.0
    }

    /// Inverse of `to_u32`
    pub const fn from_u32(v: u32) -> PhysicalType {
        PhysicalType(v)
    }

    const fn scalar_tag(self) -> u32 {
        if self.0 & Self::NAMED_BIT != 0 {
            (self.0 >> Self::NAMED_TAG_SHIFT) & 0xF
        } else if self.0 <= ScalarType::Pointer as u32 {
            self.0
        } else {
            0
        }
    }

    pub const fn as_scalar(self) -> Option<ScalarType> {
        ScalarType::from_tag(self.scalar_tag() as u8)
    }

    pub const fn expect_scalar(&self) -> ScalarType {
        self.as_scalar().unwrap()
    }

    pub const fn named_scalar(self) -> Option<NamedScalarId> {
        if self.0 & Self::NAMED_BIT != 0 && self.scalar_tag() != 0 {
            NamedScalarId::from_u32(self.0 & Self::NAMED_ID_MASK)
        } else {
            None
        }
    }

    /// The machine representation: a named scalar without its identity
    pub const fn machine(self) -> PhysicalType {
        match self.as_scalar() {
            Some(st) => Self::scalar(st),
            None if self.is_empty() => Self::EMPTY,
            None => self,
        }
    }

    pub const fn expect_agg(&self) -> AggregateTypeId {
        debug_assert!(self.is_agg());
        AggregateTypeId::from_u32(self.0).unwrap()
    }

    pub const fn is_ptr(self) -> bool {
        self.scalar_tag() == ScalarType::Pointer as u32
    }

    pub const fn is_agg(self) -> bool {
        self.0 >= Self::MIN_AGG_ID && self.0 & Self::NAMED_BIT == 0
    }

    pub const fn is_scalar(self) -> bool {
        self.scalar_tag() != 0
    }

    pub fn is_int(self) -> bool {
        match self.as_scalar() {
            Some(st) => st.is_int(),
            None => false,
        }
    }

    pub fn is_float(self) -> bool {
        match self.as_scalar() {
            Some(st) => st.is_float(),
            None => false,
        }
    }

    pub const fn empty(align: u32) -> PhysicalType {
        debug_assert!(align.is_power_of_two());
        match align.trailing_zeros() {
            0 => Self::EMPTY,
            align_log2 => PhysicalType(Self::NAMED_BIT | align_log2),
        }
    }

    pub const fn is_empty(self) -> bool {
        self.0 == 0 || (self.0 & Self::NAMED_BIT != 0 && self.scalar_tag() == 0)
    }

    pub const fn empty_align(self) -> u32 {
        debug_assert!(self.is_empty());
        1 << (self.0 & Self::NAMED_ID_MASK)
    }

    pub fn as_enum(self) -> PhysicalTypeEnum {
        if let Some(st) = self.as_scalar() {
            return PhysicalTypeEnum::Scalar(st);
        }
        if self.is_empty() {
            PhysicalTypeEnum::Empty
        } else {
            PhysicalTypeEnum::Agg(AggregateTypeId::from_u32(self.0).unwrap())
        }
    }

    pub const fn scalar(st: ScalarType) -> PhysicalType {
        PhysicalType(st.to_tag() as u32)
    }

    pub const fn named(st: ScalarType, id: NamedScalarId) -> PhysicalType {
        debug_assert!(id.as_u32() <= Self::NAMED_ID_MASK);
        PhysicalType(Self::NAMED_BIT | (st.to_tag() as u32) << Self::NAMED_TAG_SHIFT | id.as_u32())
    }

    pub const fn agg(agg_id: AggregateTypeId) -> PhysicalType {
        debug_assert!(agg_id.as_u32() >= Self::MIN_AGG_ID);
        debug_assert!(agg_id.as_u32() & Self::NAMED_BIT == 0);
        PhysicalType(agg_id.as_u32())
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PhysicalTypeEnum {
    Scalar(ScalarType),
    Agg(AggregateTypeId),
    /// All zero-sized type ids compile to the Empty variant, so zero-sized behavior is
    /// handled consistently everywhere
    Empty,
}

impl PhysicalTypeEnum {
    pub fn kind_name(&self) -> &'static str {
        match self {
            PhysicalTypeEnum::Scalar(_) => "scalar",
            PhysicalTypeEnum::Agg(_) => "agg",
            PhysicalTypeEnum::Empty => "empty",
        }
    }

    pub fn is_agg(&self) -> bool {
        matches!(self, PhysicalTypeEnum::Agg(_))
    }

    #[track_caller]
    pub fn expect_agg(&self) -> AggregateTypeId {
        match self {
            PhysicalTypeEnum::Agg(id) => *id,
            _ => panic!("Expected agg on {}", self.kind_name()),
        }
    }

    #[track_caller]
    pub fn expect_scalar(&self) -> ScalarType {
        match self {
            PhysicalTypeEnum::Scalar(s) => *s,
            _ => panic!("Expected scalar"),
        }
    }
    pub fn as_scalar(&self) -> Option<ScalarType> {
        match self {
            PhysicalTypeEnum::Scalar(s) => Some(*s),
            _ => None,
        }
    }

    pub fn is_scalar(&self) -> bool {
        matches!(self, PhysicalTypeEnum::Scalar(_))
    }

    pub fn is_empty(&self) -> bool {
        matches!(self, PhysicalTypeEnum::Empty)
    }
}

#[derive(Clone, Copy)]
pub struct StructField {
    pub offset: u32,
    pub field_t: PhysicalType,
    pub name: StringId,
}

#[derive(Clone, Copy)]
pub struct SumPt {
    pub tag_pt: PhysicalType,
    pub struct_repr: AggregateTypeId,
    pub variants: MSlice<SumVariantPt, TypedProgram>,
    pub payload_offset: u32,
}

#[derive(Clone, Copy)]
pub struct SumVariantPt {
    pub index: u32,
    pub tag: TypedIntValue,
    pub payload: Option<PhysicalType>,
}

#[derive(Clone, Copy)]
pub struct UnionMember {
    pub name: StringId,
    pub ty: PhysicalType,
}

#[derive(Clone, Copy)]
pub enum AggType {
    Struct { fields: MSlice<StructField, TypedProgram>, packed: bool },
    Array { element_pt: PhysicalType, len: u32 },
    Vector { element_pt: PhysicalType, len: u32 },
    Union { members: MSlice<UnionMember, TypedProgram> },
    Sum(SumPt),
    Opaque { size: u32, align: u32 },
}

impl AggType {
    #[track_caller]
    pub fn expect_array(&self) -> (PhysicalType, u32) {
        match self {
            AggType::Array { element_pt: element_t, len } => (*element_t, *len),
            _ => panic!("Expected array agg type"),
        }
    }

    #[track_caller]
    pub fn expect_vector(&self) -> (ScalarType, u32) {
        match self {
            AggType::Vector { element_pt, len } => (element_pt.expect_scalar(), *len),
            _ => panic!("Expected vector agg type"),
        }
    }

    #[track_caller]
    pub fn expect_sum(&self) -> &SumPt {
        match self {
            AggType::Sum(sum) => sum,
            _ => panic!("Expected sum agg type"),
        }
    }

    #[track_caller]
    pub fn expect_struct(&self) -> MSlice<StructField, TypedProgram> {
        match self {
            AggType::Struct { fields, .. } => *fields,
            _ => panic!("Expected struct agg type"),
        }
    }

    pub fn is_packed_struct(&self) -> bool {
        matches!(self, AggType::Struct { packed: true, .. })
    }
}

nz_u32_id!(AggregateTypeId);
nz_u32_id!(NamedScalarId);
#[derive(Clone, Copy)]
pub struct AggregateTypeRecord {
    pub agg_type: AggType,
    pub origin_type_id: TypeId,
    pub layout: Layout,
    /// The alignment the content wants regardless of packing
    pub natural_align: u32,
    pub has_misaligned_fields: bool,
}

#[derive(Clone, Copy)]
pub struct TypeIdents {
    pub(crate) tag: StringId,
    pub(crate) payload: StringId,
}

impl TypedProgram {
    pub fn add_type(&mut self, typ: Type) -> TypeId {
        let hash = if typ.is_deduped() {
            let hash = Self::hash_type(&self.mem, &self.lambda_types, &typ, None);
            if let Some(existing) = self.find_type(hash, &typ, None) {
                return existing;
            }
            Some(hash)
        } else {
            None
        };

        let type_id = self.types.add(typ);
        self.type_instance_info.add_expected_id(None, type_id);
        self.type_defn_info.add_expected_id(None, type_id);
        if let Some(hash) = hash {
            self.insert_type_dedup(hash, type_id);
        }

        let variable_counts = self.compute_type_info(type_id);
        self.type_variable_counts.add_expected_id(variable_counts, type_id);

        debug_assert_eq!(self.type_variable_counts.len(), self.types.len());
        debug_assert_eq!(self.type_instance_info.len(), self.types.len());
        debug_assert_eq!(self.type_defn_info.len(), self.types.len());

        type_id
    }

    pub fn set_type(&mut self, id: TypeId, type_value: Type, defn_info: Option<TypeDefnInfo>) {
        *self.types.get_mut(id) = type_value;
        *self.type_defn_info.get_mut(id) = defn_info;
        let variable_counts = self.compute_type_info(id);
        *self.type_variable_counts.get_mut(id) = variable_counts;
        self.phys_types.grow_and_set(id, None);
        self.index_type(id);
    }

    fn find_type(&self, hash: u64, typ: &Type, defn_info: Option<&TypeDefnInfo>) -> Option<TypeId> {
        self.type_dedup
            .find(hash, |&id| {
                self.type_eq(
                    typ,
                    self.types.get(id),
                    defn_info,
                    self.type_defn_info.get(id).as_ref(),
                )
            })
            .copied()
    }

    fn insert_type_dedup(&mut self, hash: u64, id: TypeId) {
        let (mem, lambda_types) = (&self.mem, &self.lambda_types);
        let (types, defns) = (&self.types, &self.type_defn_info);
        self.type_dedup.insert_unique(hash, id, |&id| {
            Self::hash_type(mem, lambda_types, types.get(id), *defns.get(id))
        });
    }

    fn index_type(&mut self, id: TypeId) {
        let typ = self.types.get(id);
        if !typ.is_deduped() || self.type_instance_info.get(id).is_some() {
            return;
        }
        let defn_info = self.type_defn_info.get(id);
        let hash = Self::hash_type(&self.mem, &self.lambda_types, typ, *defn_info);
        debug_assert!(self.find_type(hash, typ, defn_info.as_ref()).is_none());
        self.insert_type_dedup(hash, id);
    }

    pub(crate) fn rebuild_type_indexes(&mut self) {
        let mem = &self.mem;
        let slices = &self.type_slices;
        let hash_slice = |&id: &TypeSliceId| Self::type_slice_hash(mem.getn(*slices.get(id)));
        self.type_slice_dedup = hashbrown::HashTable::with_capacity(slices.len());
        for id in slices.iter_ids() {
            self.type_slice_dedup.insert_unique(hash_slice(&id), id, hash_slice);
        }
        self.type_dedup = hashbrown::HashTable::with_capacity(self.types.len());
        self.type_specializations = hashbrown::HashTable::new();
        for id in self.types.iter_ids() {
            if self.type_instance_info.get(id).is_some() {
                self.insert_specialization(id);
            } else {
                self.index_type(id);
            }
        }
    }

    /// The `Type` slot of a reserved id stays unset until `set_type`; instance info and
    /// variable counts are initialized so the id can be referenced by other types meanwhile
    pub fn reserve_type_id(&mut self) -> TypeId {
        let id = self.types.reserve_id();
        let id2 = self.type_instance_info.add_expected_id(None, id);
        let id3 = self.type_variable_counts.add_expected_id(TypeInfo::EMPTY, id);
        let id4 = self.type_defn_info.add_expected_id(None, id);
        debug_assert_eq!(id, id2);
        debug_assert_eq!(id, id3);
        debug_assert_eq!(id, id4);
        self.phys_types.grow_and_set(id, Some(PhysicalTypeResult::No));
        id
    }

    /// Reserve the result id for an in-flight or deferred generic instantiation and register
    /// it in the specialization cache, so that a recursive mention of the same (generic, args)
    /// resolves to this id instead of recursing forever
    pub fn reserve_instance_id(
        &mut self,
        generic_parent: TypeId,
        type_args: TypeSliceId,
    ) -> TypeId {
        let id = self.reserve_type_id();
        let mut counts = TypeInfo::EMPTY;
        for arg in self.get_type_slice(type_args) {
            counts = counts.add(self.type_variable_counts.get(*arg));
        }
        *self.type_variable_counts.get_mut(id) = counts;
        *self.type_instance_info.get_mut(id) =
            Some(GenericInstanceInfo { generic_parent, type_args });
        self.insert_specialization(id);
        id
    }

    pub fn add_reference_type(&mut self, inner_type: TypeId) -> TypeId {
        if let Type::Function(_) = self.types.get(inner_type) {
            return self.add_function_pointer_type(inner_type);
        }
        self.add_type(Type::Reference(ReferenceType { inner_type }))
    }

    pub fn add_function_type(
        &mut self,
        logical_params: &[FnParamType],
        return_type: TypeId,
        is_lambda: bool,
    ) -> TypeId {
        self.add_type_with_storage(|mem| {
            let mut physical_params = mem.new_list(logical_params.len() as u32 + is_lambda as u32);
            if is_lambda {
                physical_params
                    .push(FnParamType { type_id: POINTER_TYPE_ID, kind: FnParamKind::Plain });
            }
            physical_params.extend(logical_params);
            Type::Function(FunctionType {
                physical_params: physical_params.to_slice(),
                return_type,
                is_lambda,
            })
        })
    }

    pub fn add_function_pointer_type(&mut self, function_type_id: TypeId) -> TypeId {
        self.add_type(Type::FunctionPointer(FunctionPointerType { function_type_id }))
    }

    pub fn add_function_id_reference_type(
        &mut self,
        function_id: FunctionId,
        function_type: TypeId,
    ) -> TypeId {
        self.add_type(Type::FunctionIdReference(FunctionIdReferenceType {
            function_id,
            function_type,
        }))
    }

    pub fn get_pt_natural_align(&self, pt: PhysicalType) -> u32 {
        match pt.as_enum() {
            PhysicalTypeEnum::Empty => pt.empty_align(),
            PhysicalTypeEnum::Scalar(s) => s.get_layout().align,
            PhysicalTypeEnum::Agg(agg_id) => self.agg_types.get(agg_id).natural_align,
        }
    }

    pub fn pt_has_misaligned_fields(&self, pt: PhysicalType) -> bool {
        match pt.as_enum() {
            PhysicalTypeEnum::Agg(agg_id) => self.agg_types.get(agg_id).has_misaligned_fields,
            _ => false,
        }
    }

    pub fn visit_pt_leaves(
        &self,
        pt: PhysicalType,
        offset: u32,
        visit: &mut impl FnMut(u32, ScalarType, u32),
    ) {
        match pt.as_enum() {
            PhysicalTypeEnum::Empty => {}
            PhysicalTypeEnum::Scalar(st) => visit(offset, st, 1),
            PhysicalTypeEnum::Agg(agg_id) => match self.agg_types.get(agg_id).agg_type {
                AggType::Struct { fields, .. } => {
                    for f in self.mem.getn(fields) {
                        self.visit_pt_leaves(f.field_t, offset + f.offset, visit)
                    }
                }
                AggType::Array { element_pt, len } => {
                    let element_layout = self.get_pt_layout(element_pt);
                    for i in 0..len {
                        let element_offset = element_layout.offset_at_index(i as usize) as u32;
                        self.visit_pt_leaves(element_pt, offset + element_offset, visit)
                    }
                }
                AggType::Vector { element_pt, len } => {
                    visit(offset, element_pt.expect_scalar(), len)
                }
                AggType::Union { members } => {
                    for m in self.mem.getn(members) {
                        self.visit_pt_leaves(m.ty, offset, visit)
                    }
                }
                AggType::Sum(e) => {
                    self.visit_pt_leaves(PhysicalType::agg(e.struct_repr), offset, visit)
                }
                AggType::Opaque { size, .. } => {
                    for i in 0..size {
                        visit(offset + i, ScalarType::I8, 1)
                    }
                }
            },
        }
    }

    pub fn get_pt_eightbyte_classes(&self, pt: PhysicalType) -> ([RegisterClass; 2], u32) {
        let mut classes = [RegisterClass::Initial; 2];
        let mut active_bits2 = 0;
        self.visit_pt_leaves(pt, 0, &mut |offset, st, lanes| {
            let size = st.get_layout().size * lanes;
            let start_bits = offset * 8;
            let end_bits = start_bits + size * 8;
            debug_assert!(end_bits <= 128);
            let class = if lanes > 1 && size >= 8 {
                RegisterClass::Float
            } else {
                RegisterClass::of_scalar(st)
            };
            for i in (start_bits / 64)..end_bits.div_ceil(64) {
                classes[i as usize] = classes[i as usize].combine(class);
            }
            if end_bits > 64 {
                active_bits2 = active_bits2.max(end_bits - 64);
            }
        });
        (classes, active_bits2)
    }

    pub fn get_pt_homogeneous_aggregate(&self, pt: PhysicalType) -> Option<HomogeneousAggregate> {
        const MAX_HFA_MEMBERS: u32 = 4;
        let size = self.get_pt_layout(pt).size;
        if size == 0 {
            return None;
        }
        let mut base: Option<HomogeneousAggregate> = None;
        let mut homogeneous = true;
        let mut slots: u32 = 0;
        self.visit_pt_leaves(pt, 0, &mut |offset, st, lanes| {
            let leaf = HomogeneousAggregate { element: st, lanes, count: 1 };
            let base = *base.get_or_insert(leaf);
            let base_size = base.base_size();
            let same_base = if lanes == 1 {
                base.lanes == 1 && st == base.element
            } else {
                base.lanes > 1 && leaf.base_size() == base_size
            };
            if !same_base
                || (lanes == 1 && !st.is_float())
                || offset % base_size != 0
                || offset / base_size >= MAX_HFA_MEMBERS
            {
                homogeneous = false;
                return;
            }
            slots |= 1 << (offset / base_size);
        });
        let base = base?;
        let count = size / base.base_size();
        if homogeneous
            && size.is_multiple_of(base.base_size())
            && count <= MAX_HFA_MEMBERS
            && slots == (1 << count) - 1
        {
            Some(HomogeneousAggregate { count, ..base })
        } else {
            None
        }
    }

    pub fn get_pt_vector_registers(
        &self,
        pt: PhysicalType,
        is_return: bool,
        target: crate::compiler::Target,
    ) -> Option<HomogeneousAggregate> {
        let PhysicalTypeEnum::Agg(agg_id) = pt.as_enum() else {
            return None;
        };
        let agg_record = self.agg_types.get(agg_id);
        let size = agg_record.layout.size;
        let bare_vector = match agg_record.agg_type {
            AggType::Vector { element_pt, len } => Some(HomogeneousAggregate {
                element: element_pt.expect_scalar(),
                lanes: len,
                count: 1,
            }),
            _ => None,
        };
        let homogeneous = self.get_pt_homogeneous_aggregate(pt);
        match target.arch() {
            crate::compiler::Arch::Arm | crate::compiler::Arch::Wasm => match homogeneous {
                Some(ha) if ha.lanes == 1 || matches!(ha.base_size(), 8 | 16) => Some(ha),
                _ if is_return && size <= 4 && target != crate::compiler::Target::Arm64Linux => {
                    bare_vector
                }
                _ => None,
            },
            crate::compiler::Arch::Intel => match homogeneous {
                Some(ha) if ha.lanes > 1 && ha.count == 1 && size >= 16 => {
                    let vector_abi_bytes = self.plan.config.vector_abi_bytes(&self.plan.strings);
                    if size <= vector_abi_bytes || (is_return && bare_vector.is_some()) {
                        Some(ha)
                    } else {
                        None
                    }
                }
                _ => None,
            },
        }
    }

    fn make_union_type(&mut self, origin_type_id: TypeId, members: &[UnionMember]) -> PhysicalType {
        let mut size = 0;
        let mut align = 1;
        let mut natural_align = 1;
        let mut misaligned_fields = false;
        for m in members {
            let layout = self.get_pt_layout(m.ty);
            if layout.size > size {
                size = layout.size
            }
            if layout.align > align {
                align = layout.align
            }
            natural_align = natural_align.max(self.get_pt_natural_align(m.ty));
            misaligned_fields |= self.pt_has_misaligned_fields(m.ty);
        }
        let union_layout = Layout { size, align };
        if size == 0 {
            PhysicalType::empty(align)
        } else {
            let members = self.mem.pushn(members);
            let agg_id = self.agg_types.add(AggregateTypeRecord {
                agg_type: AggType::Union { members },
                origin_type_id,
                layout: union_layout,
                natural_align,
                has_misaligned_fields: misaligned_fields,
            });
            PhysicalType::agg(agg_id)
        }
    }

    pub fn add_value_type(
        &mut self,
        family_type_id: TypeId,
        value_id: Option<StaticValueId>,
    ) -> TypeId {
        self.add_type(Type::StaticValue(StaticValueType { family_type_id, value_id }))
    }

    pub fn add_type_with_storage(
        &mut self,
        make_type: impl FnOnce(&mut kmem::Mem<TypedProgram>) -> Type,
    ) -> TypeId {
        let mark = self.mem.mark();
        let ty = make_type(&mut self.mem);
        let type_count = self.types.len();
        let type_id = self.add_type(ty);
        if self.types.len() == type_count {
            self.mem.reset_to(mark);
        }
        type_id
    }

    pub fn get_inference_hole(&mut self, index: u32, static_type: Option<TypeId>) -> TypeId {
        if static_type.is_none() {
            if let Some(&cached) = self.hole_type_cache.get(index as usize) {
                if cached != TypeId::PENDING {
                    return cached;
                }
            }
        }
        let type_id = self.add_type(Type::InferenceHole(InferenceHoleType { index, static_type }));
        if static_type.is_none() {
            let index = index as usize;
            if self.hole_type_cache.len() <= index {
                self.hole_type_cache.resize(index + 1, TypeId::PENDING);
            }
            self.hole_type_cache[index] = type_id;
        }
        type_id
    }

    /// The two types of types that we need to treat as 'static' types are Static types themselves
    /// and type parameters with a constraint to a specific static, which is basically the same
    /// thing since it can have no other constraints
    pub fn get_value_type_id_of_type(&self, type_id: TypeId) -> Option<TypeId> {
        match self.types.get(type_id) {
            Type::StaticValue(_vt) => Some(type_id),
            Type::TypeParameter(tp) if tp.static_constraint.is_some() => {
                let t = tp.static_constraint.unwrap();
                debug_assert!(self.types.get(t).as_value_type().is_some());
                Some(t)
            }
            Type::InferenceHole(ih) if ih.static_type.is_some() => {
                let t = ih.static_type.unwrap();
                debug_assert!(self.types.get(t).as_value_type().is_some());
                Some(t)
            }
            _ => None,
        }
    }

    pub fn get_static_type_of_type(&self, type_id: TypeId) -> Option<StaticValueType> {
        match self.get_value_type_id_of_type(type_id) {
            None => None,
            Some(type_id) => Some(*self.types.get(type_id).as_value_type().unwrap()),
        }
    }

    #[inline]
    pub fn get_struct_field(&self, type_id: TypeId, field_index: usize) -> &StructTypeField {
        self.mem.get_nth(self.types.get(type_id).expect_struct().fields, field_index)
    }

    pub fn get_struct_field_by_name(
        &self,
        type_id: TypeId,
        name: StringId,
    ) -> Option<(usize, &StructTypeField)> {
        self.types.get(type_id).expect_struct().find_field(&self.mem, name)
    }

    pub fn get_type_family_type(&self, type_id: TypeId) -> TypeId {
        match self.get_static_type_of_type(type_id) {
            Some(svt) => svt.family_type_id,
            None => type_id,
        }
    }

    pub fn visit_type_members(
        &self,
        base_type: TypeId,
        access: TypeMemberAccessKind,
        mut visit: impl FnMut(StringId, TypeMemberKind),
    ) {
        let b = &self.ast.idents.b;
        let (dot, colon) = (Some(TypeMemberAccessKind::Dot), Some(TypeMemberAccessKind::Colon));
        let mut offer = |name, member_access: Option<TypeMemberAccessKind>, kind| {
            if member_access.is_none_or(|member_access| member_access == access) {
                visit(name, kind);
            }
        };

        // A generic instance: its type arguments, by parameter name
        if let Some(spec_info) = self.get_instance_info(base_type) {
            let generic = self.types.get(spec_info.generic_parent).expect_generic();
            let type_args = self.get_type_slice(spec_info.type_args);
            for (param, type_arg) in self.mem.getn(generic.params).iter().zip(type_args) {
                let name = self.get_type_parameter(*param).name;
                offer(name, None, TypeMemberKind::Type(*type_arg));
            }
        }
        match self.types.get(base_type) {
            Type::Sum(sum) => {
                for variant in self.mem.getn(sum.variants) {
                    if let Some(payload) = variant.payload {
                        offer(variant.name, colon, TypeMemberKind::Type(payload));
                    }
                }
                offer(b.tag_enum, dot, TypeMemberKind::TagEnum);
            }
            Type::Struct(struct_type) => {
                for field in self.mem.getn(struct_type.fields) {
                    offer(field.name, dot, TypeMemberKind::Type(field.type_id));
                }
            }
            Type::Reference(reference) => {
                offer(b.value, None, TypeMemberKind::Type(reference.inner_type));
            }
            Type::Function(_) | Type::FunctionIdReference(_) => {
                let (function_type_id, declaration) = match self.types.get(base_type) {
                    Type::FunctionIdReference(fr) => (fr.function_type, Some(fr.function_id)),
                    _ => (base_type, None),
                };
                let fun = self.types.get(function_type_id).as_function().unwrap();
                offer(b.return_, None, TypeMemberKind::Type(fun.return_type));
                for (index, param) in self.mem.getn(fun.logical_params()).iter().enumerate() {
                    let name = self.get_param_name(declaration, index);
                    offer(name, None, TypeMemberKind::Type(param.type_id));
                }
            }
            Type::Array(array_type) => {
                offer(b.element, None, TypeMemberKind::Type(array_type.element_type));
            }
            _ => {}
        }
    }

    pub fn visit_builtin_members(
        &self,
        receiver_type: TypeId,
        mut visit: impl FnMut(StringId, BuiltinMemberKind),
    ) {
        let b = &self.ast.idents.b;
        match self.types.get(self.get_type_id_dereferenced(receiver_type)) {
            Type::Sum(_) => visit(b.tag, BuiltinMemberKind::TagEnum),
            Type::Enum(e) => visit(b.value, BuiltinMemberKind::Field(e.int_type.type_id())),
            Type::Array(_) => visit(b.len, BuiltinMemberKind::Method(SIZE_TYPE_ID)),
            _ => {}
        }
        let receiver = self.types.get(receiver_type);
        match receiver {
            Type::Integer(integer) if integer.width() > NumericWidth::B8 => {
                visit(b.low, BuiltinMemberKind::ToTarget)
            }
            Type::Float(_) => visit(b.trunc, BuiltinMemberKind::ToTarget),
            _ => {}
        }
        if matches!(receiver, Type::Integer(_) | Type::Float(_)) {
            for (name, float) in [(b.to_f32, F32_TYPE_ID), (b.to_f64, F64_TYPE_ID)] {
                if receiver_type != float {
                    visit(name, BuiltinMemberKind::Method(float));
                }
            }
        }
        visit(b.as_, BuiltinMemberKind::ToTarget);
        visit(b.narrow, BuiltinMemberKind::ToTarget);
        let to_dyn = match receiver {
            Type::AbilityObject(_) | Type::LambdaObject(_) => {
                BuiltinMemberKind::Method(receiver_type)
            }
            _ => BuiltinMemberKind::ToDyn(self.extract_function_type_from_functionlike(receiver)),
        };
        visit(b.to_dyn, to_dyn);
        if let Some(svt) = self.get_static_type_of_type(receiver_type) {
            visit(b.from_static, BuiltinMemberKind::Method(svt.family_type_id));
        }
    }

    pub fn get_builtin_member(
        &self,
        name: StringId,
        receiver_type: TypeId,
    ) -> Option<BuiltinMemberKind> {
        let mut found = None;
        self.visit_builtin_members(receiver_type, |member, kind| {
            if member == name {
                found = Some(kind);
            }
        });
        found
    }

    #[track_caller]
    pub fn get_type_parameter(&self, type_id: TypeId) -> &TypeParameter {
        if let Type::TypeParameter(tv) = self.types.get(type_id) {
            tv
        } else {
            panic!("Expected type variable on type {}", type_id)
        }
    }

    pub fn get_instance_info(&self, type_id: TypeId) -> Option<&GenericInstanceInfo> {
        self.type_instance_info.get(type_id).as_ref()
    }

    pub fn get_defn_info(&self, type_id: TypeId) -> Option<TypeDefnInfo> {
        *self.type_defn_info.get(type_id)
    }

    pub fn get_companion_namespace(&self, type_id: TypeId) -> Option<NamespaceId> {
        let info = self.get_defn_info(type_id)?;
        let defn_scope_id = self.namespaces.get(info.namespace_id).scope_id;
        let namespace_id = self.scopes.find_namespace_local(defn_scope_id, info.name)?;
        if self.namespaces.get(namespace_id).namespace_type == NamespaceKind::TypeCompanion {
            Some(namespace_id)
        } else {
            None
        }
    }

    pub fn add_lambda(
        &mut self,
        function_type_id: TypeId,
        environment_struct: TypedExprId,
        environment_type: TypeId,
        body_function_id: FunctionId,
        parsed_id: ParsedId,
    ) -> TypeId {
        let lambda_type_id = self.lambda_types.add(LambdaType {
            function_type: function_type_id,
            env_type: environment_type,
            parsed_id,
            function_id: body_function_id,
            environment_struct,
        });
        let lambda_type_id = self.add_type(Type::Lambda(lambda_type_id));
        lambda_type_id
    }

    pub const LAMBDA_OBJECT_FN_PTR_INDEX: usize = 0;
    pub const LAMBDA_OBJECT_ENV_PTR_INDEX: usize = 1;
    pub const ABILITY_OBJECT_TABLE_INDEX: usize = 0;
    pub const ABILITY_OBJECT_STATE_INDEX: usize = 1;

    pub fn get_ability_object_table_type(&self, ao: &AbilityObjectType) -> TypeId {
        self.get_struct_field(ao.struct_representation, Self::ABILITY_OBJECT_TABLE_INDEX).type_id
    }

    pub fn add_lambda_object(&mut self, function_type_id: TypeId) -> TypeId {
        let function_type = *self.types.get(function_type_id).as_function().unwrap();
        let function_type_id = self.add_function_type(
            self.mem.getn(function_type.logical_params()),
            function_type.return_type,
            true,
        );
        let fn_ptr_type = self.add_function_pointer_type(function_type_id);
        let fields = [
            StructTypeField {
                name: self.ast.idents.b.fn_ptr,
                type_id: fn_ptr_type,
                annotations: MSlice::empty(),
                span: Span::NONE,
            },
            StructTypeField {
                name: self.ast.idents.b.env_ptr,
                type_id: POINTER_TYPE_ID,
                annotations: MSlice::empty(),
                span: Span::NONE,
            },
        ];
        let struct_representation = self
            .add_struct_type(&fields, RecordKind::Struct)
            .unwrap_or_else(|e| self.ice("lambda object fields", Some(&e)));
        self.add_type(Type::LambdaObject(LambdaObjectType {
            function_type: function_type_id,
            struct_representation,
        }))
    }

    pub fn get_type_id_dereferenced(&self, type_id: TypeId) -> TypeId {
        match self.types.get(type_id) {
            Type::Reference(r) => r.inner_type,
            _ => type_id,
        }
    }

    pub fn type_count(&self) -> usize {
        self.types.len()
    }

    pub fn get_type_variable_counts(&self, type_id: TypeId) -> TypeInfo {
        *self.type_variable_counts.get(type_id)
    }

    pub fn get_sum_as_niched(&self, sum: &SumType) -> Option<NichedSum> {
        let &[a, b] = self.mem.getn(sum.variants) else { return None };
        let (null_variant, pointer_variant) = match (a.is_null, b.is_null) {
            (true, _) => (a, b),
            (_, true) => (b, a),
            _ => return None,
        };
        match pointer_variant.payload {
            Some(payload) if matches!(self.types.get(payload), Type::Reference(_)) => {
                Some(NichedSum { null_variant, pointer_variant })
            }
            _ => None,
        }
    }

    pub fn get_sum_zero_variant(&self, sum: &SumType) -> Option<TypedSumVariant> {
        match self.get_sum_as_niched(sum) {
            Some(niched) => Some(niched.null_variant),
            None => self.mem.getn(sum.variants).iter().find(|v| v.tag_value.is_zero()).copied(),
        }
    }

    pub fn is_variant_inhabited(&self, variant: &TypedSumVariant) -> bool {
        match variant.payload {
            None => true,
            Some(payload) => self.type_variable_counts.get(payload).is_inhabited,
        }
    }

    /// Computes 'supplementary' type info like type hole counts, zero-safeness, other flags
    /// Prefer to add stuff here rather than creating a new traversal
    pub fn compute_type_info(&self, type_id: TypeId) -> TypeInfo {
        let mut info = self.compute_type_info_structural(type_id);
        if let Some(instance) = self.type_instance_info.get(type_id) {
            for arg in self.get_type_slice(instance.type_args) {
                let arg_info = self.type_variable_counts.get(*arg);
                info.inference_hole_count += arg_info.inference_hole_count;
                info.type_parameter_count += arg_info.type_parameter_count;
                info.unresolved_static_count += arg_info.unresolved_static_count;
            }
        }
        info
    }

    fn compute_type_info_structural(&self, type_id: TypeId) -> TypeInfo {
        const EMPTY: TypeInfo = TypeInfo::EMPTY;
        debug!("count_type_variables of {} {}", type_id, self.types.get(type_id).kind_name());

        match self.types.get(type_id) {
            Type::TypeParameter(_tp) => TypeInfo::type_param(),
            Type::FunctionTypeParameter(ftp) => {
                let base_info = TypeInfo::type_param();
                let fn_info = self.type_variable_counts.get(ftp.function_type);
                base_info.add(fn_info)
            }
            Type::InferenceHole(_hole) => TypeInfo::inference_hole(),
            Type::Char => EMPTY,
            Type::Integer(_) => EMPTY,
            Type::Float(_) => EMPTY,
            Type::Bool => EMPTY,
            Type::Pointer => EMPTY,
            Type::Struct(struc) => {
                let mut result = EMPTY;
                for field in self.mem.getn(struc.fields).iter() {
                    result = result.add(self.type_variable_counts.get(field.type_id))
                }
                result
            }
            Type::Reference(refer) => {
                let mut counts = *self.type_variable_counts.get(refer.inner_type);
                counts.is_zero_safe = false;
                counts.is_inhabited = true;
                counts
            }
            Type::Sum(e) => {
                let mut result = EMPTY;
                let mut has_inhabited_variant = false;
                for v in self.mem.getn(e.variants) {
                    let payload = match v.payload {
                        None => &EMPTY,
                        Some(payload) => self.type_variable_counts.get(payload),
                    };
                    result = result.add(payload);
                    has_inhabited_variant |= self.is_variant_inhabited(v);
                }
                result.is_zero_safe = match self.get_sum_zero_variant(e).map(|v| v.payload) {
                    None => false,
                    Some(None) => true,
                    Some(Some(payload)) => self.type_variable_counts.get(payload).is_zero_safe,
                };
                result.is_inhabited = has_inhabited_variant;
                result
            }
            Type::Opaque(_) => EMPTY,
            Type::Enum(enum_type) => {
                let mut result = EMPTY;
                let mut has_zero_member = false;
                for member in self.mem.getn(enum_type.member_values) {
                    if member.int_value.is_zero() {
                        has_zero_member = true
                    }
                }
                result.is_zero_safe = has_zero_member;
                result
            }
            Type::Never => TypeInfo { is_inhabited: false, is_zero_safe: false, ..EMPTY },
            // The real answer here would be, all the type variables on the RHS that aren't one of
            // the params. In other words, all FREE type variables
            Type::Generic(_gen) => EMPTY,
            Type::Function(fun) => {
                let mut result = EMPTY;
                for param in self.mem.getn(fun.physical_params).iter() {
                    result = result.add(self.type_variable_counts.get(param.type_id))
                }
                result = result.add(self.type_variable_counts.get(fun.return_type));
                result.is_zero_safe = true;
                result.is_inhabited = true;
                result
            }
            Type::FunctionPointer(fp) => {
                let mut result = *self.type_variable_counts.get(fp.function_type_id);
                result.is_zero_safe = false;
                result.is_inhabited = true;
                result
            }
            Type::FunctionIdReference(fr) => *self.type_variable_counts.get(fr.function_type),
            Type::Lambda(lambda_id) => {
                let lambda = self.lambda_types.get(*lambda_id);
                let mut result = self
                    .type_variable_counts
                    .get(lambda.function_type)
                    .add(self.type_variable_counts.get(lambda.env_type));
                result.is_inhabited = true;
                result
            }
            // But a lambda object is generic if its function is generic
            Type::LambdaObject(co) => {
                let mut result = *self.type_variable_counts.get(co.function_type);
                result.is_zero_safe = false;
                result.is_inhabited = true;
                result
            }
            // An ability object is generic if any of its impl arguments are:
            Type::AbilityObject(ao) => {
                let mut result = EMPTY;
                for arg in self.get_type_slice(ao.signature.impl_arguments) {
                    result = result.add(self.type_variable_counts.get(*arg));
                }
                result.is_zero_safe = false;
                result.is_inhabited = true;
                result
            }
            Type::StaticValue(svt) => {
                let this = if svt.value_id.is_none() {
                    TypeInfo {
                        inference_hole_count: 0,
                        type_parameter_count: 0,
                        unresolved_static_count: 1,
                        is_zero_safe: true,
                        is_inhabited: true,
                    }
                } else {
                    EMPTY
                };
                let inner = self.type_variable_counts.get(svt.family_type_id);
                let mut result = this.add(inner);
                result.is_inhabited = true;
                result
            }
            Type::Array(arr) | Type::Vector(arr) => {
                let element = self.type_variable_counts.get(arr.element_type);
                let is_empty = self.get_type_as_i64(arr.size_type) == Some(0);
                let mut result = element.add(self.type_variable_counts.get(arr.size_type));
                result.is_zero_safe = element.is_zero_safe || is_empty;
                result.is_inhabited = element.is_inhabited || is_empty;
                result
            }
        }
    }

    // PHYSICAL TYPE STUFF /////////////////////////////////////////////////////

    pub fn get_pt_layout(&self, pt: PhysicalType) -> Layout {
        match pt.as_enum() {
            PhysicalTypeEnum::Empty => Layout { size: 0, align: pt.empty_align() },
            PhysicalTypeEnum::Scalar(s) => s.get_layout(),
            PhysicalTypeEnum::Agg(agg_id) => self.agg_types.get(agg_id).layout,
        }
    }

    pub fn get_value_of_static_type(&self, type_id: TypeId) -> Option<&StaticValue> {
        match self.types.get(type_id) {
            Type::StaticValue(StaticValueType { value_id: Some(value_id), .. }) => {
                Some(self.static_values.get(*value_id))
            }
            _ => None,
        }
    }

    pub fn get_type_as_i64(&self, size_type: TypeId) -> Option<i64> {
        match self.get_value_of_static_type(size_type) {
            Some(StaticValue::Int(TypedIntValue::I64(i))) => Some(*i),
            _ => None,
        }
    }

    fn make_named_scalar(&mut self, st: ScalarType, origin: TypeId) -> PhysicalType {
        PhysicalType::named(st, self.named_scalars.add(origin))
    }

    pub fn is_pt_sign_extended(&self, pt: PhysicalType) -> Option<bool> {
        match (pt.as_scalar(), pt.named_scalar()) {
            (Some(st), Some(id)) if st.is_abi_extended() => {
                Some(self.expect_named_scalar_int_type(id).is_signed())
            }
            _ => None,
        }
    }

    pub fn expect_named_scalar_int_type(&self, id: NamedScalarId) -> IntegerType {
        match self.types.get(*self.named_scalars.get(id)) {
            Type::Sum(sum) => sum.tag_type,
            t => t.expect_int_type(),
        }
    }

    pub fn compute_physical_type(&mut self, type_id: TypeId) -> PhysicalTypeResult {
        if !self.type_variable_counts.get(type_id).is_inhabited {
            return PhysicalTypeResult::No;
        }
        match self.types.get(type_id) {
            t @ (Type::Char | Type::Bool | Type::Integer(_) | Type::Enum(_)) => {
                let st = t.expect_int_type().get_scalar_type();
                PhysicalTypeResult::Yes(self.make_named_scalar(st, type_id))
            }
            Type::Float(f) => PhysicalTypeResult::Yes(PhysicalType::scalar(f.get_scalar_type())),
            Type::Reference(_) => {
                PhysicalTypeResult::Yes(self.make_named_scalar(ScalarType::Pointer, type_id))
            }
            Type::Pointer | Type::FunctionPointer(_) => {
                PhysicalTypeResult::Yes(PhysicalType::scalar(ScalarType::Pointer))
            }
            Type::Array(array) => {
                let count = self.get_type_as_i64(array.size_type);
                match count {
                    None => PhysicalTypeResult::No,
                    Some(len) => match self.get_physical_type(array.element_type) {
                        PhysicalTypeResult::No if len == 0 => {
                            PhysicalTypeResult::Yes(PhysicalType::EMPTY)
                        }
                        PhysicalTypeResult::No => PhysicalTypeResult::No,
                        PhysicalTypeResult::Yes(element_pt) => {
                            let elem_layout = self.get_pt_layout(element_pt);
                            let layout = elem_layout.array_me(len as usize);
                            if layout.size == 0 {
                                return PhysicalTypeResult::Yes(PhysicalType::empty(layout.align));
                            }
                            let natural_align = self.get_pt_natural_align(element_pt);
                            let misaligned_fields = self.pt_has_misaligned_fields(element_pt)
                                || (len > 1 && !elem_layout.stride().is_multiple_of(natural_align));
                            let record = AggregateTypeRecord {
                                agg_type: AggType::Array { element_pt, len: len as u32 },
                                origin_type_id: type_id,
                                layout,
                                natural_align,
                                has_misaligned_fields: misaligned_fields,
                            };
                            let id = self.agg_types.add(record);
                            PhysicalTypeResult::Yes(PhysicalType::agg(id))
                        }
                    },
                }
            }
            Type::Vector(vec) => {
                let count = self.get_type_as_i64(vec.size_type);
                match count {
                    None => PhysicalTypeResult::No,
                    Some(len) => match self.get_physical_type(vec.element_type) {
                        PhysicalTypeResult::Yes(element_pt) if element_pt.as_scalar().is_some() => {
                            let layout =
                                element_pt.expect_scalar().get_layout().vector_me(len as usize);
                            let record = AggregateTypeRecord {
                                agg_type: AggType::Vector { element_pt, len: len as u32 },
                                origin_type_id: type_id,
                                layout,
                                natural_align: layout.align,
                                has_misaligned_fields: false,
                            };
                            let id = self.agg_types.add(record);
                            PhysicalTypeResult::Yes(PhysicalType::agg(id))
                        }
                        _ => PhysicalTypeResult::No,
                    },
                }
            }
            Type::Struct(s) => match s.record_kind {
                RecordKind::Struct | RecordKind::Packed => {
                    let packed = s.record_kind == RecordKind::Packed;
                    let s_fields = s.fields;
                    let mut fields = self.tmp.new_list(s.fields.len());
                    let mut layout = Layout::ZERO_SIZED;
                    let mut natural_align = 1;
                    let mut misaligned_fields = false;
                    for field in self.mem.getn(s_fields) {
                        match self.get_physical_type(field.type_id) {
                            PhysicalTypeResult::No => return PhysicalTypeResult::No,
                            PhysicalTypeResult::Yes(field_pt) => {
                                let field_layout = self.get_pt_layout(field_pt);
                                let offset = if packed {
                                    layout.append_to_aggregate_packed(field_layout)
                                } else {
                                    layout.append_to_aggregate(field_layout)
                                };
                                let field_natural = self.get_pt_natural_align(field_pt);
                                natural_align = natural_align.max(field_natural);
                                misaligned_fields |= self.pt_has_misaligned_fields(field_pt)
                                    || offset % field_natural != 0;
                                fields.push(StructField {
                                    field_t: field_pt,
                                    offset,
                                    name: field.name,
                                });
                            }
                        }
                    }
                    if layout.size == 0 {
                        PhysicalTypeResult::Yes(PhysicalType::empty(layout.align))
                    } else if let [field] = fields.as_slice()
                        && !packed
                        && field.field_t.as_scalar().is_some_and(|st| !st.is_abi_extended())
                    {
                        PhysicalTypeResult::Yes(field.field_t)
                    } else {
                        let fields_handle = self.mem.pushn(fields.as_slice());
                        let agg_id = self.agg_types.add(AggregateTypeRecord {
                            agg_type: AggType::Struct { fields: fields_handle, packed },
                            origin_type_id: type_id,
                            layout,
                            natural_align,
                            has_misaligned_fields: misaligned_fields,
                        });
                        PhysicalTypeResult::Yes(PhysicalType::agg(agg_id))
                    }
                }
                RecordKind::Union => {
                    let u_fields = s.fields;
                    let mut members = self.tmp.new_list(u_fields.len());
                    for field in self.mem.getn(u_fields) {
                        match self.get_physical_type(field.type_id) {
                            PhysicalTypeResult::No => return PhysicalTypeResult::No,
                            PhysicalTypeResult::Yes(field_pt) => {
                                members.push(UnionMember { name: field.name, ty: field_pt });
                            }
                        }
                    }

                    let union = self.make_union_type(type_id, members.as_slice());
                    PhysicalTypeResult::Yes(union)
                }
            },
            Type::Sum(e) => {
                if self.get_sum_as_niched(e).is_some() {
                    return PhysicalTypeResult::Yes(PhysicalType::scalar(ScalarType::Pointer));
                }
                let variant_count = e.variants.len();

                let tag_scalar = e.tag_type.get_scalar_type();
                let tag_layout = tag_scalar.get_layout();

                let mut physical_variants = self.tmp.new_list(variant_count);
                let mut union_members = self.tmp.new_list(variant_count);

                let e = self.types.get(type_id).expect_sum();

                for v in self.mem.getn(e.variants) {
                    if !self.is_variant_inhabited(v) {
                        continue;
                    }
                    let payload = match v.payload {
                        None => None,
                        Some(payload) => match self.get_physical_type(payload) {
                            PhysicalTypeResult::No => return PhysicalTypeResult::No,
                            PhysicalTypeResult::Yes(payload_pt) => {
                                union_members.push(UnionMember { name: v.name, ty: payload_pt });
                                Some(payload_pt)
                            }
                        },
                    };
                    physical_variants.push(SumVariantPt {
                        index: v.index,
                        tag: v.tag_value,
                        payload,
                    });
                }

                let union_id = self.make_union_type(type_id, union_members.as_slice());
                let union_layout = self.get_pt_layout(union_id);

                let tag_pt = self.make_named_scalar(tag_scalar, type_id);
                let mut struct_layout = tag_layout;
                let tag_field =
                    StructField { offset: 0, field_t: tag_pt, name: self.type_idents.tag };
                let union_offset = struct_layout.append_to_aggregate(union_layout);
                let payload_field = StructField {
                    offset: union_offset,
                    field_t: union_id,
                    name: self.type_idents.payload,
                };
                let fields = self.mem.pushn(&[tag_field, payload_field]);
                let union_natural = self.get_pt_natural_align(union_id);
                let natural_align = tag_layout.align.max(union_natural);
                let misaligned_fields =
                    self.pt_has_misaligned_fields(union_id) || union_offset % union_natural != 0;
                let struct_repr = self.agg_types.add(AggregateTypeRecord {
                    agg_type: AggType::Struct { fields, packed: false },
                    origin_type_id: type_id,
                    layout: struct_layout,
                    natural_align,
                    has_misaligned_fields: misaligned_fields,
                });
                let agg_sum = AggType::Sum(SumPt {
                    tag_pt,
                    struct_repr,
                    variants: self.mem.pushn(physical_variants.as_slice()),
                    payload_offset: union_offset,
                });
                let sum_agg_id = self.agg_types.add(AggregateTypeRecord {
                    agg_type: agg_sum,
                    origin_type_id: type_id,
                    layout: struct_layout,
                    natural_align,
                    has_misaligned_fields: misaligned_fields,
                });
                PhysicalTypeResult::Yes(PhysicalType::agg(sum_agg_id))
            }
            Type::Opaque(opaque) if opaque.size == 0 => {
                PhysicalTypeResult::Yes(PhysicalType::empty(opaque.align))
            }
            Type::Opaque(opaque) => {
                let opaque_agg_id = self.agg_types.add(AggregateTypeRecord {
                    agg_type: AggType::Opaque { size: opaque.size, align: opaque.align },
                    origin_type_id: type_id,
                    layout: opaque.layout(),
                    natural_align: opaque.align,
                    has_misaligned_fields: false,
                });
                PhysicalTypeResult::Yes(PhysicalType::agg(opaque_agg_id))
            }
            Type::Lambda(lam_id) => {
                let lam = self.lambda_types.get(*lam_id);
                self.add_physical_duplicate(type_id, lam.env_type)
            }
            Type::LambdaObject(lam_obj) => {
                self.add_physical_duplicate(type_id, lam_obj.struct_representation)
            }
            Type::AbilityObject(ao) => {
                self.add_physical_duplicate(type_id, ao.struct_representation)
            }
            Type::StaticValue(_) | Type::FunctionIdReference(_) => {
                PhysicalTypeResult::Yes(PhysicalType::EMPTY)
            }
            Type::Never
            | Type::Function(_)
            | Type::Generic(_)
            | Type::TypeParameter(_)
            | Type::FunctionTypeParameter(_)
            | Type::InferenceHole(_) => PhysicalTypeResult::No,
        }
    }

    pub fn add_physical_duplicate(
        &mut self,
        origin_type_id: TypeId,
        other: TypeId,
    ) -> PhysicalTypeResult {
        match self.get_physical_type(other) {
            PhysicalTypeResult::No => PhysicalTypeResult::No,
            orig @ PhysicalTypeResult::Yes(other_pt) => match other_pt.as_enum() {
                PhysicalTypeEnum::Empty => orig,
                PhysicalTypeEnum::Scalar(_) => orig,
                PhysicalTypeEnum::Agg(agg_id) => {
                    let r = self.agg_types.get(agg_id);
                    let r_new = AggregateTypeRecord { origin_type_id, ..*r };
                    let new_id = self.agg_types.add(r_new);
                    PhysicalTypeResult::Yes(PhysicalType::agg(new_id))
                }
            },
        }
    }

    // Works for enum variants too
    pub fn get_struct_field_offset(&self, pt: PhysicalType, field_index: u32) -> Option<u32> {
        let agg_id = match pt.as_enum() {
            PhysicalTypeEnum::Empty => return Some(0),
            PhysicalTypeEnum::Scalar(_) => return if field_index == 0 { Some(0) } else { None },
            PhysicalTypeEnum::Agg(agg_id) => agg_id,
        };
        match self.agg_types.get(agg_id).agg_type {
            AggType::Sum(e) => {
                self.get_struct_field_offset(PhysicalType::agg(e.struct_repr), field_index)
            }
            AggType::Struct { fields, .. } => {
                if field_index < fields.len() {
                    let field_type = self.mem.get_nth(fields, field_index as usize);
                    Some(field_type.offset)
                } else {
                    None
                }
            }
            AggType::Union { .. } => Some(0),
            AggType::Array { .. } => None,
            AggType::Vector { .. } => None,
            AggType::Opaque { .. } => None,
        }
    }

    pub fn get_agg_struct_layout(
        &self,
        struct_agg_id: AggregateTypeId,
    ) -> MSlice<StructField, TypedProgram> {
        match self.agg_types.get(struct_agg_id).agg_type {
            AggType::Sum(e) => self.get_agg_struct_layout(e.struct_repr),
            AggType::Struct { fields, .. } => fields,
            AggType::Array { .. } => panic!("Array is not a struct"),
            AggType::Vector { .. } => panic!("vector is not a struct"),
            AggType::Union { .. } => panic!("union has no struct-like layout"),
            AggType::Opaque { .. } => panic!("opaque has no struct-like layout"),
        }
    }

    pub fn enum_value_by_name(
        &self,
        values: MSlice<ScalarEnumValue, TypedProgram>,
        name: StringId,
    ) -> Option<(usize, &'static ScalarEnumValue)> {
        self.mem.getn(values).iter().find_position(|v| v.name == name)
    }
    pub fn sum_variant_by_name(
        &self,
        variants: MSlice<TypedSumVariant, TypedProgram>,
        name: StringId,
    ) -> Option<&'static TypedSumVariant> {
        self.mem.getn(variants).iter().find(|v| v.name == name)
    }
    pub fn sum_variant_by_index(
        &self,
        variants: MSlice<TypedSumVariant, TypedProgram>,
        index: u32,
    ) -> &TypedSumVariant {
        self.mem.get_nth(variants, index as usize)
    }

    pub fn get_sum_variant_pt(&self, sum: &SumPt, variant_index: u32) -> Option<SumVariantPt> {
        self.mem.getn(sum.variants).iter().find(|v| v.index == variant_index).copied()
    }

    pub fn get_physical_type(&mut self, type_id: TypeId) -> PhysicalTypeResult {
        if let Some(result) = self.phys_types.lookup(type_id) {
            return result;
        }
        let tmp_mark = self.tmp.mark();
        let pt_result = self.compute_physical_type(type_id);
        self.tmp.reset_to(tmp_mark);
        self.phys_types.grow_and_set(type_id, Some(pt_result));
        pt_result
    }

    pub fn get_raw_scalar(&mut self, type_id: TypeId) -> Option<ScalarType> {
        match self.get_physical_type(type_id) {
            PhysicalTypeResult::Yes(_)
                if matches!(self.types.get(type_id), Type::Struct(_) | Type::Lambda(_)) =>
            {
                None
            }
            PhysicalTypeResult::Yes(pt) => match pt.as_scalar() {
                Some(ScalarType::Pointer) => None,
                scalar => scalar,
            },
            PhysicalTypeResult::No => None,
        }
    }

    pub fn get_physical_type_computed(&self, type_id: TypeId) -> PhysicalTypeResult {
        match self.phys_types.lookup(type_id) {
            Some(result) => result,
            None => panic!("physical type of {} not computed", self.type_id_to_string(type_id)),
        }
    }

    pub fn get_layout_computed(&self, type_id: TypeId) -> Option<Layout> {
        match self.get_physical_type_computed(type_id) {
            PhysicalTypeResult::No => None,
            PhysicalTypeResult::Yes(pt) => Some(self.get_pt_layout(pt)),
        }
    }

    pub fn get_layout_nonmut(&self, type_id: TypeId) -> Option<Layout> {
        match self.phys_types.lookup(type_id) {
            Some(PhysicalTypeResult::Yes(pt)) => Some(self.get_pt_layout(pt)),
            Some(PhysicalTypeResult::No) | None => None,
        }
    }

    pub fn get_layout(&mut self, type_id: TypeId) -> Option<Layout> {
        match self.get_physical_type(type_id) {
            PhysicalTypeResult::No => None,
            PhysicalTypeResult::Yes(pt) => Some(self.get_pt_layout(pt)),
        }
    }

    pub fn get_as_container_instance(&self, type_id: TypeId) -> Option<(TypeId, ContainerKind)> {
        if let Some(info) = self.get_instance_info(type_id) {
            if info.generic_parent == self.builtin_types.list() {
                Some((self.get_type_slice(info.type_args)[0], ContainerKind::List))
            } else if info.generic_parent == self.builtin_types.buffer() {
                Some((self.get_type_slice(info.type_args)[0], ContainerKind::Buffer))
            } else if info.generic_parent == self.builtin_types.span() {
                Some((self.get_type_slice(info.type_args)[0], ContainerKind::Span))
            } else {
                None
            }
        } else if let Type::Array(array_type) = self.types.get(type_id) {
            Some((array_type.element_type, ContainerKind::Array))
        } else {
            None
        }
    }

    /// Element type of a static linear container: one of the container generics,
    /// or an inline-element array/vector
    pub fn get_linear_container_element(&self, type_id: TypeId) -> Option<TypeId> {
        match self.types.get(type_id) {
            Type::Array(a) | Type::Vector(a) => Some(a.element_type),
            _ => self.get_as_container_instance(type_id).map(|p| p.0),
        }
    }

    pub fn get_instance_arg(&self, type_id: TypeId, generic_parent: TypeId) -> Option<TypeId> {
        match self.get_instance_info(type_id) {
            Some(info) if info.generic_parent == generic_parent => {
                Some(self.get_type_slice(info.type_args)[0])
            }
            _ => None,
        }
    }

    fn type_slice_hash(ids: &[TypeId]) -> u64 {
        use std::hash::{Hash, Hasher};
        let mut h = fxhash::FxHasher::default();
        ids.hash(&mut h);
        h.finish()
    }

    pub fn intern_type_slice(&mut self, ids: &[TypeId]) -> TypeSliceId {
        let hash = Self::type_slice_hash(ids);
        let (mem, slices) = (&self.mem, &self.type_slices);
        if let Some(&id) = self.type_slice_dedup.find(hash, |&id| mem.getn(*slices.get(id)) == ids)
        {
            return id;
        }
        let handle = self.mem.pushn(ids);
        let id = self.type_slices.add(handle);
        let (mem, slices) = (&self.mem, &self.type_slices);
        self.type_slice_dedup
            .insert_unique(hash, id, |&id| Self::type_slice_hash(mem.getn(*slices.get(id))));
        id
    }

    pub fn get_type_slice(&self, id: TypeSliceId) -> &'static [TypeId] {
        self.mem.getn(*self.type_slices.get(id))
    }

    fn specialization_hash(generic: TypeId, args: &[TypeId]) -> u64 {
        use std::hash::Hash;
        let mut h = fxhash::FxHasher::default();
        generic.hash(&mut h);
        args.hash(&mut h);
        h.finish()
    }

    fn hash_specialization(
        instances: &VPool<Option<GenericInstanceInfo>, TypeId>,
        mem: &kmem::Mem<TypedProgram>,
        type_slices: &VPool<TypeIdSlice, TypeSliceId>,
        id: TypeId,
    ) -> u64 {
        let info = instances.get(id).unwrap();
        Self::specialization_hash(info.generic_parent, mem.getn(*type_slices.get(info.type_args)))
    }

    pub fn get_specialization(&self, generic: TypeId, args: &[TypeId]) -> Option<TypeId> {
        self.type_specializations
            .find(Self::specialization_hash(generic, args), |&id| {
                let info = self.type_instance_info.get(id).unwrap();
                info.generic_parent == generic && self.get_type_slice(info.type_args) == args
            })
            .copied()
    }

    fn insert_specialization(&mut self, instance: TypeId) {
        let (instances, mem, type_slices) =
            (&self.type_instance_info, &self.mem, &self.type_slices);
        self.type_specializations.insert_unique(
            Self::hash_specialization(instances, mem, type_slices, instance),
            instance,
            |&id| Self::hash_specialization(instances, mem, type_slices, id),
        );
    }

    pub(crate) fn reserve_type_tables(&mut self, source_bytes: usize) {
        let (mem, lambda_types) = (&self.mem, &self.lambda_types);
        let (types, defns) = (&self.types, &self.type_defn_info);
        self.type_dedup.reserve(source_bytes / 48, |&id| {
            Self::hash_type(mem, lambda_types, types.get(id), *defns.get(id))
        });
        let slices = &self.type_slices;
        self.type_slice_dedup
            .reserve(source_bytes / 400, |&id| Self::type_slice_hash(mem.getn(*slices.get(id))));
        let instances = &self.type_instance_info;
        self.type_specializations.reserve(source_bytes / 160, |&id| {
            Self::hash_specialization(instances, mem, slices, id)
        });
    }

    pub fn pt_to_string(&self, t: PhysicalType) -> String {
        let mut s = String::new();
        self.display_pt(&mut s, t).unwrap();
        s
    }

    pub fn display_pt(&self, w: &mut impl std::fmt::Write, t: PhysicalType) -> std::fmt::Result {
        match t.as_enum() {
            PhysicalTypeEnum::Empty => w.write_str("{}"),
            PhysicalTypeEnum::Scalar(st) => write!(w, "{}", st),
            PhysicalTypeEnum::Agg(agg) => match self.agg_types.get(agg).agg_type {
                AggType::Sum(e) => {
                    w.write_str("sum ")?;
                    self.display_pt(w, PhysicalType::agg(e.struct_repr))?;
                    Ok(())
                }
                AggType::Struct { fields, packed } => {
                    if packed {
                        w.write_str("packed ")?;
                    }
                    w.write_str("{ ")?;
                    for (index, field) in self.mem.getn(fields).iter().enumerate() {
                        self.display_pt(w, field.field_t)?;
                        let last = index == fields.len() as usize - 1;
                        if !last {
                            w.write_str(", ")?;
                        }
                    }
                    w.write_str(" }")?;
                    Ok(())
                }
                AggType::Array { len, element_pt: t } => {
                    w.write_str("[")?;
                    self.display_pt(w, t)?;
                    write!(w, " x {}]", len)?;
                    Ok(())
                }
                AggType::Vector { len, element_pt } => {
                    write!(w, "<")?;
                    self.display_pt(w, element_pt)?;
                    write!(w, " x {}>", len)
                }
                AggType::Union { members } => {
                    write!(w, "union {{ ")?;
                    for (index, m) in self.mem.getn(members).iter().enumerate() {
                        self.display_pt(w, m.ty)?;
                        let is_last = index == members.len() as usize - 1;
                        if !is_last {
                            write!(w, ", ")?;
                        }
                    }
                    write!(w, " }}")?;
                    Ok(())
                }
                AggType::Opaque { size, align } => {
                    write!(w, "opaque[{}, {}]", size, align)
                }
            },
        }
    }
}

// Talks about the 4 kinds of contiguous 'collection' / 'container' types that
// the compiler knows about
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub enum ContainerKind {
    Array,
    Buffer,
    Span,
    List,
}

impl ContainerKind {
    pub fn name(&self) -> &'static str {
        match self {
            ContainerKind::Span => "span",
            ContainerKind::Array => "array",
            ContainerKind::Buffer => "buffer",
            ContainerKind::List => "list",
        }
    }
}
