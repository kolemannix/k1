use std::fmt::{Display, Formatter, Write};
use std::io::IsTerminal;

use crate::kmem::{self, Handle, List, MSS2, MSlice};
use crate::rawref::RawRef;
use crate::typer;
use crate::typer::types::IntegerType;
use crate::typer::{ExternProvider, Linkage, MessageLevel, ModuleId};
use crate::vpool::VPool;
use crate::{impl_copy_if_small, kpath, lex::*, nz_u32_id, static_assert_size};
use TokenKind as K;
pub use idents::{IdentPool, IdentSlice, IdentSpanned, Interner, QIdent, StringId};

nz_u32_id!(ParsedTypeDefnId);
nz_u32_id!(ParsedFunctionId);
nz_u32_id!(ParsedMacroId);
nz_u32_id!(ParsedGlobalId);

nz_u32_id!(ParsedAbilityId);
nz_u32_id!(ParsedAbilityImplId);

nz_u32_id!(ParsedNamespaceId);
nz_u32_id!(ParsedExprId);
nz_u32_id!(ParsedStmtId);
nz_u32_id!(ParsedTypeExprId);

nz_u32_id!(ParsedPatternId);
nz_u32_id!(ParsedUseId);

#[derive(Clone, Copy)]
pub struct ParsedUse {
    pub target: QIdent,
    pub alias: Option<StringId>,
    pub exposed: bool,
    pub span: Span,
}

#[derive(Clone, Copy)]
pub struct ParsedDefer {
    pub binder: Option<(StringId, Span)>,
    pub expr: ParsedExprId,
    pub span: Span,
}

pub type FileId = u32;

#[cfg(test)]
mod highlight_test;
#[cfg(test)]
mod parse_test;

pub mod highlight;
mod idents;

#[derive(PartialEq, Eq, Copy, Clone, Hash)]
pub enum ParsedId {
    Use(ParsedUseId),
    Function(ParsedFunctionId),
    Macro(ParsedMacroId),
    TypeDefn(ParsedTypeDefnId),
    Namespace(ParsedNamespaceId),
    Ability(ParsedAbilityId),
    AbilityImpl(ParsedAbilityImplId),
    Global(ParsedGlobalId),
    Expression(ParsedExprId),
    TypeExpression(ParsedTypeExprId),
    Pattern(ParsedPatternId),
    StaticDefn(ParsedExprId),
}

impl Display for ParsedId {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self {
            ParsedId::Use(id) => write!(f, "use#{}", id.0),
            ParsedId::Function(id) => write!(f, "fn#{}", id.0),
            ParsedId::Macro(id) => write!(f, "macro#{}", id.0),
            ParsedId::TypeDefn(id) => write!(f, "type#{}", id.0),
            ParsedId::Namespace(id) => write!(f, "ns#{}", id.0),
            ParsedId::Ability(id) => write!(f, "ability#{}", id.0),
            ParsedId::AbilityImpl(id) => write!(f, "ability_impl#{}", id.0),
            ParsedId::Global(id) => write!(f, "global#{}", id.0),
            ParsedId::Expression(id) => write!(f, "expr#{}", id.0),
            ParsedId::TypeExpression(id) => write!(f, "type_expr#{}", id.0),
            ParsedId::Pattern(id) => write!(f, "pattern#{}", id.0),
            ParsedId::StaticDefn(id) => write!(f, "static#{}", id.0),
        }
    }
}

impl ParsedId {
    pub fn expect_type_defn(self) -> ParsedTypeDefnId {
        match self {
            ParsedId::TypeDefn(id) => id,
            _ => panic!("Expected type definition"),
        }
    }

    pub fn as_function_id(&self) -> Option<ParsedFunctionId> {
        match self {
            ParsedId::Function(fn_id) => Some(*fn_id),
            _ => None,
        }
    }

    pub fn as_macro_id(&self) -> Option<ParsedMacroId> {
        match self {
            ParsedId::Macro(macro_id) => Some(*macro_id),
            _ => None,
        }
    }

    pub fn as_global_id(&self) -> Option<ParsedGlobalId> {
        match self {
            ParsedId::Global(global_id) => Some(*global_id),
            _ => None,
        }
    }

    pub fn as_namespace_id(&self) -> Option<ParsedNamespaceId> {
        match self {
            ParsedId::Namespace(ns_id) => Some(*ns_id),
            _ => None,
        }
    }
}

impl From<ParsedTypeExprId> for ParsedId {
    fn from(id: ParsedTypeExprId) -> Self {
        ParsedId::TypeExpression(id)
    }
}

impl From<ParsedExprId> for ParsedId {
    fn from(id: ParsedExprId) -> Self {
        ParsedId::Expression(id)
    }
}

impl From<ParsedTypeDefnId> for ParsedId {
    fn from(id: ParsedTypeDefnId) -> Self {
        ParsedId::TypeDefn(id)
    }
}

impl From<ParsedFunctionId> for ParsedId {
    fn from(id: ParsedFunctionId) -> Self {
        ParsedId::Function(id)
    }
}

impl ParsedId {
    /// 'definition' here means a top-level construct, what Rust calls an 'item'.
    pub fn is_a_definition(&self) -> bool {
        match self {
            ParsedId::Function(_) => true,
            ParsedId::Macro(_) => true,
            ParsedId::TypeDefn(_) => true,
            ParsedId::Ability(_) => true,
            ParsedId::AbilityImpl(_) => true,
            ParsedId::Global(_) => true,
            ParsedId::Namespace(_) => true,
            ParsedId::Expression(_) => false,
            ParsedId::TypeExpression(_) => false,
            ParsedId::Pattern(_) => false,
            ParsedId::Use(_) => true,
            ParsedId::StaticDefn(_) => true,
        }
    }
}

#[derive(Clone, Copy)]
pub struct ParsedListLiteral {
    pub ty: Option<ParsedTypeExprId>,
    pub elements: AstSlice<ParsedExprId>,
}

#[derive(Clone, Copy)]
pub struct ParsedIntLiteral {
    pub magnitude: u64,
    pub is_negative: bool,
    pub suffix: Option<IntegerType>,
}

#[derive(Clone, Copy)]
pub enum ParsedLiteral {
    Char(u8),
    Int(ParsedIntLiteral),
    Float { text_span: Span },
    Bool(bool),
    String(StringId),
}

#[derive(Clone, Copy)]
pub struct ExecStaticTypeExpr {
    pub body_expr: ParsedExprId,
    pub span: Span,
}

#[derive(Clone)]
pub struct ParsedCallArg {
    pub name: Option<StringId>,
    pub value: ParsedExprId,
    pub is_explicit_context: bool,
}
impl_copy_if_small!(12, ParsedCallArg);

impl ParsedCallArg {
    pub fn unnamed(value: ParsedExprId) -> ParsedCallArg {
        ParsedCallArg { value, name: None, is_explicit_context: false }
    }
}

#[derive(Clone)]
pub struct NamedTypeArg {
    pub name: Option<StringId>,
    pub type_expr: ParsedTypeExprId,
    pub span: Span,
}
impl_copy_if_small!(16, NamedTypeArg);

static_assert_size!(ParsedCall, 32);
/// Calling a named function
/// Supports type parameters and method syntax
#[derive(Clone, Copy)]
pub struct ParsedCall {
    pub name: QIdent,
    type_args: AstHandle<AstSlice<NamedTypeArg>>,
    pub args: AstSlice<ParsedCallArg>,
    pub is_method: bool,
}

impl ParsedCall {
    pub fn make(
        mem: &mut kmem::Mem<ParsedProgram>,
        name: QIdent,
        type_args: AstSlice<NamedTypeArg>,
        args: AstSlice<ParsedCallArg>,
        is_method: bool,
    ) -> ParsedCall {
        ParsedCall { name, type_args: mem.push_slice_h(type_args), args, is_method }
    }

    pub fn without_type_args(
        name: QIdent,
        args: AstSlice<ParsedCallArg>,
        is_method: bool,
    ) -> ParsedCall {
        ParsedCall { name, type_args: AstHandle::nil(), args, is_method }
    }

    pub fn with_args(&self, args: AstSlice<ParsedCallArg>, is_method: bool) -> ParsedCall {
        ParsedCall { args, is_method, ..*self }
    }

    pub fn type_args(&self, mem: &kmem::Mem<ParsedProgram>) -> AstSlice<NamedTypeArg> {
        mem.get_slice_h(self.type_args)
    }

    pub fn has_explicit_context_args(&self, mem: &kmem::Mem<ParsedProgram>) -> bool {
        mem.getn(self.args).iter().any(|a| a.is_explicit_context)
    }

    pub fn receiver_arg_index(&self, mem: &kmem::Mem<ParsedProgram>) -> Option<usize> {
        mem.getn(self.args).iter().position(|a| !a.is_explicit_context)
    }
}

/// 'Calling' an expression. Used for indirect calls or calls by pointer
#[derive(Clone, Copy)]
pub struct ParsedExprCall {
    pub called_expr: ParsedExprId,
    pub args: AstSlice<ParsedCallArg>,
}

#[derive(Clone, Copy)]
pub struct ParsedLet {
    pub name: StringId,
    pub type_expr: Option<ParsedTypeExprId>,
    pub value: Option<ParsedExprId>,
    /// `let(context(impl <ability>, ..)) x`: abilities keying this context variable
    pub context_abilities: AstSlice<TypeApplication>,
    pub span: Span,
    flags: u8,
}

impl ParsedLet {
    pub const FLAG_CONTEXT: u8 = 1 << 0;
    pub const FLAG_RETURNED: u8 = 1 << 2;

    pub fn set_context(&mut self) {
        self.flags |= Self::FLAG_CONTEXT;
    }
    pub fn is_context(&self) -> bool {
        self.flags & Self::FLAG_CONTEXT != 0
    }

    pub fn set_returned(&mut self) {
        self.flags |= Self::FLAG_RETURNED;
    }
    pub fn is_returned(&self) -> bool {
        self.flags & Self::FLAG_RETURNED != 0
    }
}

#[derive(Clone, Copy)]
pub struct BinaryOp {
    pub op_kind: BinaryOpKind,
    pub operator_span: Span,
    pub lhs: ParsedExprId,
    pub rhs: ParsedExprId,
}

#[derive(Clone, Copy)]
pub struct ParsedNot {
    pub expr: ParsedExprId,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BinaryOpKind {
    // Arith
    Add,
    Subtract,
    Multiply,
    Divide,
    Rem,

    // Cmp
    Less,
    LessEqual,
    Greater,
    GreaterEqual,

    // Boolean operations
    And,
    Or,

    // Bitwise
    BitAnd,
    BitOr,
    BitXor,
    BitShiftLeft,
    BitShiftRight,

    // Equality
    Equals,
    NotEquals,

    // Other
    OptionalElse,
    Pipe,
}

impl BinaryOpKind {
    pub fn kind_name(&self) -> &'static str {
        match self {
            BinaryOpKind::Add => "add",
            BinaryOpKind::Subtract => "sub",
            BinaryOpKind::Multiply => "mul",
            BinaryOpKind::Divide => "div",
            BinaryOpKind::Rem => "rem",
            BinaryOpKind::Less => "lt",
            BinaryOpKind::LessEqual => "le",
            BinaryOpKind::Greater => "gt",
            BinaryOpKind::GreaterEqual => "ge",
            BinaryOpKind::And => "and",
            BinaryOpKind::Or => "or",
            BinaryOpKind::BitAnd => "bitand",
            BinaryOpKind::BitOr => "bitor",
            BinaryOpKind::BitXor => "bitxor",
            BinaryOpKind::BitShiftLeft => "bitshl",
            BinaryOpKind::BitShiftRight => "bitshr",
            BinaryOpKind::Equals => "eq",
            BinaryOpKind::NotEquals => "neq",
            BinaryOpKind::OptionalElse => "else",
            BinaryOpKind::Pipe => "pipe",
        }
    }
}

impl AsRef<str> for BinaryOpKind {
    fn as_ref(&self) -> &str {
        match self {
            BinaryOpKind::Add => "+",
            BinaryOpKind::Subtract => "-",
            BinaryOpKind::Multiply => "*",
            BinaryOpKind::Divide => "/",
            BinaryOpKind::Rem => "%",
            BinaryOpKind::Less => "<",
            BinaryOpKind::Greater => ">",
            BinaryOpKind::LessEqual => "<=",
            BinaryOpKind::GreaterEqual => ">=",
            BinaryOpKind::And => "and",
            BinaryOpKind::Or => "or",
            BinaryOpKind::BitAnd => "&",
            BinaryOpKind::BitOr => "|",
            BinaryOpKind::BitXor => "^",
            BinaryOpKind::BitShiftLeft => "<<",
            BinaryOpKind::BitShiftRight => ">>",
            BinaryOpKind::Equals => "==",
            BinaryOpKind::NotEquals => "!=",
            BinaryOpKind::OptionalElse => "?",
            BinaryOpKind::Pipe => "|",
        }
    }
}

impl Display for BinaryOpKind {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        f.write_str(self.as_ref())
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum AssocDir {
    Left,
    Right,
}

impl BinaryOpKind {
    // C's precedence set, except bitwise ops bind above comparisons (as in Rust and
    // Zig), rejecting C's historic `a & b == c` quirk
    #[inline]
    fn precedence(&self) -> usize {
        use BinaryOpKind as B;
        match self {
            B::Pipe => 104,
            B::Multiply | B::Divide | B::Rem => 100,
            B::Add | B::Subtract => 90,
            B::BitShiftLeft | B::BitShiftRight => 85,
            B::BitAnd => 84,
            B::BitXor => 83,
            B::BitOr => 82,
            B::Less | B::LessEqual | B::Greater | B::GreaterEqual => 80,
            B::Equals | B::NotEquals => 78,
            B::And => 70,
            B::Or => 66,
            B::OptionalElse => 65,
        }
    }

    #[inline]
    fn assoc_dir(&self) -> AssocDir {
        match self {
            // I changed just this one for now to fix `is ... and ...` chains
            BinaryOpKind::And => AssocDir::Right,

            BinaryOpKind::Add => AssocDir::Left,
            BinaryOpKind::Subtract => AssocDir::Left,
            BinaryOpKind::Multiply => AssocDir::Left,
            BinaryOpKind::Divide => AssocDir::Left,
            BinaryOpKind::Rem => AssocDir::Left,
            BinaryOpKind::Less => AssocDir::Left,
            BinaryOpKind::LessEqual => AssocDir::Left,
            BinaryOpKind::Greater => AssocDir::Left,
            BinaryOpKind::GreaterEqual => AssocDir::Left,
            BinaryOpKind::Or => AssocDir::Left,
            BinaryOpKind::BitAnd => AssocDir::Left,
            BinaryOpKind::BitOr => AssocDir::Left,
            BinaryOpKind::BitXor => AssocDir::Left,
            BinaryOpKind::BitShiftLeft => AssocDir::Left,
            BinaryOpKind::BitShiftRight => AssocDir::Left,
            BinaryOpKind::Equals => AssocDir::Left,
            BinaryOpKind::NotEquals => AssocDir::Left,
            BinaryOpKind::OptionalElse => AssocDir::Left,
            BinaryOpKind::Pipe => AssocDir::Left,
        }
    }

    #[inline]
    pub fn from_tokenkind(kind: TokenKind) -> Option<BinaryOpKind> {
        BINOP_OF_TOKEN[kind as usize]
    }
}

const BINOP_OF_TOKEN: [Option<BinaryOpKind>; 256] = {
    let mut table = [None; 256];
    table[TokenKind::Plus as usize] = Some(BinaryOpKind::Add);
    table[TokenKind::Minus as usize] = Some(BinaryOpKind::Subtract);
    table[TokenKind::Asterisk as usize] = Some(BinaryOpKind::Multiply);
    table[TokenKind::Slash as usize] = Some(BinaryOpKind::Divide);
    table[TokenKind::LAngle as usize] = Some(BinaryOpKind::Less);
    table[TokenKind::RAngle as usize] = Some(BinaryOpKind::Greater);
    table[TokenKind::LAngleLAngle as usize] = Some(BinaryOpKind::BitShiftLeft);
    table[TokenKind::RAngleRAngle as usize] = Some(BinaryOpKind::BitShiftRight);
    table[TokenKind::LessEqual as usize] = Some(BinaryOpKind::LessEqual);
    table[TokenKind::GreaterEqual as usize] = Some(BinaryOpKind::GreaterEqual);
    table[TokenKind::KeywordAnd as usize] = Some(BinaryOpKind::And);
    table[TokenKind::KeywordOr as usize] = Some(BinaryOpKind::Or);
    table[TokenKind::EqualsEquals as usize] = Some(BinaryOpKind::Equals);
    table[TokenKind::BangEquals as usize] = Some(BinaryOpKind::NotEquals);
    table[TokenKind::QuestionMark as usize] = Some(BinaryOpKind::OptionalElse);
    table[TokenKind::Percent as usize] = Some(BinaryOpKind::Rem);
    table[TokenKind::PipePipe as usize] = Some(BinaryOpKind::Pipe);
    table[TokenKind::Amp as usize] = Some(BinaryOpKind::BitAnd);
    table[TokenKind::Pipe as usize] = Some(BinaryOpKind::BitOr);
    table[TokenKind::Caret as usize] = Some(BinaryOpKind::BitXor);
    table
};

#[derive(Clone, Copy)]
pub struct ParsedVariable {
    pub name: QIdent,
}

#[derive(Clone, Copy)]
pub struct FieldAccess {
    pub base: ParsedExprId,
    pub field_name: StringId,
    pub field_name_span: Span,
}

#[derive(Clone, Copy)]
pub enum StructValueFieldKind {
    // .{ x = "hello" }, and .{ x } as x = x
    Expr(ParsedExprId),
    // .{ x = uninit }
    Uninit,
}

#[derive(Clone, Copy)]
pub struct StructValueField {
    pub name: StringId,
    pub span: Span,
    pub value: StructValueFieldKind,
}

#[derive(Clone)]
/// Example:
/// .{ foo = 1, bar = false }
/// ^.......................^ fields
pub struct ParsedStruct {
    pub ty: Option<ParsedTypeExprId>,
    pub fields: AstSlice<StructValueField>,
}
impl_copy_if_small!(16, ParsedStruct);

#[derive(Clone, Copy)]
pub struct ParsedVariant {
    pub ty: Option<ParsedTypeExprId>,
    pub variant_name: StringId,
    /// The `:name` component alone, for LSP entities and name-level errors
    pub name_span: Span,
    pub payload: Option<ParsedExprId>,
}

#[derive(Clone, Copy)]
pub struct ParsedIsExpr {
    pub target_expression: ParsedExprId,
    pub pattern: ParsedPatternId,
}

#[derive(Copy, Clone)]
pub struct ParsedMatchCase {
    pub patterns: MSS2<ParsedPatternId, ParsedProgram>,
    pub guard_condition_expr: Option<ParsedExprId>,
    pub expression: ParsedExprId,
}

#[derive(Clone, Copy)]
pub struct ParsedMatch {
    pub match_subject: ParsedExprId,
    pub cases: AstSlice<ParsedMatchCase>,
    pub is_static: bool,
}

#[derive(Clone, Copy)]
pub struct LambdaArgDefn {
    pub binding: StringId,
    pub ty: Option<ParsedTypeExprId>,
    pub span: Span,
}

/// One entry of a lambda's capture list: `fn[a, b.&](...)`.
/// `by_ref` means the env stores the variable's address.
#[derive(Clone, Copy)]
pub struct LambdaCapture {
    pub name: StringId,
    pub by_ref: bool,
    pub span: Span,
}

#[derive(Clone, Copy)]
pub struct ParsedLambda {
    pub captures: AstSlice<LambdaCapture>,
    pub arguments: AstSlice<LambdaArgDefn>,
    pub return_type: Option<ParsedTypeExprId>,
    pub body: ParsedExprId,
}

#[derive(Clone, Copy)]
pub enum InterpolatedStringPart {
    // we could put spans on each string part if we need them
    String { string_id: StringId, span: Span },
    Expr(ParsedExprId, Option<FmtSpec>),
    Hole { spec: Option<FmtSpec>, span: Span },
}

#[derive(Clone, Copy)]
pub struct ParsedInterpolatedString {
    pub parts: AstSlice<InterpolatedStringPart>,
}

#[derive(Clone, Copy)]
pub enum ParsedStaticBlockKind {
    /// Kind: Value. The statically executed code is intended to produce a value
    /// Its main purpose is the value it produces
    Value,
    /// Kind: Metaprogram. The statically executed code is intended to emit code
    /// and be replaced by the emitted code. The main purpose is
    /// code-generating metaprograms, like derivations of pretty-printers
    /// or codecs
    Metaprogram,
    /// Kind: MacroCall. `$name(args)` at definition level. The base expr must be
    /// a call whose callee resolves to a macro; its emitted code is compiled as
    /// definitions in place
    MacroCall,
}

impl ParsedStaticBlockKind {
    pub fn is_metaprogram(&self) -> bool {
        matches!(self, ParsedStaticBlockKind::Metaprogram | ParsedStaticBlockKind::MacroCall)
    }
}

#[derive(Clone, Copy)]
pub struct ParsedStaticExpr {
    pub base_expr: ParsedExprId,
    pub kind: ParsedStaticBlockKind,
    pub compile_condition: Option<ParsedExprId>,
    pub start_span: Span,
}

#[derive(Clone, Copy)]
pub struct ParsedCode {
    pub content: Span,
}

/// A fn of one specific ability implementation, called or named as a value:
/// `to-string@(int)/to-string(x)`, `comparable@(int)/compare.&`
#[derive(Clone, Copy)]
pub struct ParsedQAbilityFn {
    pub ability_expr: AstHandle<TypeApplication>,
    pub self_name: ParsedTypeExprId,
    pub fn_expr: ParsedExprId,
}

static_assert_size!(ParsedExpr, 32);
#[derive(Clone, Copy)]
pub enum ParsedExpr {
    /// ```md
    /// <lhs: expr> == <rhs: expr>
    /// ```
    BinaryOp(BinaryOp),
    /// ```md
    /// not b
    /// ```
    Not(ParsedNot),
    /// ```md
    /// 42, "asdf"
    /// ```
    Literal(ParsedLiteral),
    /// ```md
    /// "hello, \{x}"
    /// ```
    InterpolatedString(ParsedInterpolatedString),
    /// ```md
    /// square(1, 2)
    /// ```
    Call(ParsedCall),
    /// ```md
    /// (getFunction())(1, 2)
    /// ```
    CallOnExpr(ParsedExprCall),
    /// ```md
    /// x
    /// ```
    Variable(ParsedVariable),
    /// ```md
    /// x.b, Opt.None[i32] (overloaded to handle sum constrs)
    /// ```
    FieldAccess(FieldAccess),
    /// ```md
    /// { <a: stmt>; <b: stmt>; <c: stmt> }
    /// ```
    Block(ParsedBlock),
    /// ```md
    /// if <cond: expr> <cons: expr> else <alt: expr>
    /// ```
    If(ParsedIfExpr),
    /// ```md
    /// while <cond: expr> <body: expr>
    /// ```
    While(ParsedWhileExpr),
    /// ```md
    /// loop <body: block>
    /// ```
    Loop(ParsedLoopExpr),
    /// ```md
    /// { x: <expr>, y: <expr> }
    /// ```
    Struct(ParsedStruct),
    /// ```md
    /// [<expr>, <expr>, <expr>]
    /// ```
    ListLiteral(ParsedListLiteral),
    /// ```md
    /// for <ident> in <coll: expr> do <body: expr>
    /// ```
    For(ParsedFor),
    /// ```md
    /// :<ident>
    /// :<ident>(<expr>)
    /// ```
    Variant(ParsedVariant),
    /// ```md
    /// <expr> is <pat>
    /// ```
    Is(ParsedIsExpr),
    /// ```md
    /// when <expr> is {
    /// <a: pat> -> <expr>,
    /// <b: pat> -> <expr>
    /// }
    /// ```
    Match(ParsedMatch),
    /// ```md
    /// x as u64, y as .Color
    /// ```
    Lambda(ParsedLambda),
    Builtin,
    Zero,
    Static(ParsedStaticExpr),
    Code(ParsedCode),
    QualifiedAbilityFn(ParsedQAbilityFn),
    /// ```md
    /// <inner: expr>: <ty: type-expr>
    /// ```
    TypeHint(ParsedTypeHint),
    /// ```md
    /// <base: expr>.[<element: expr>,*]
    /// ```
    Index(ParsedIndex),
    /// return <value: expr>?
    Return(ParsedReturn),
    /// break @label? <value: expr>?
    Break(ParsedBreak),
    /// continue @label?
    Continue(ParsedContinue),
}

#[derive(Clone, Copy)]
pub struct ParsedReturn {
    pub value: Option<ParsedExprId>,
}

#[derive(Clone, Copy)]
pub struct ParsedBreak {
    pub label: Option<StringId>,
    pub value: Option<ParsedExprId>,
}

#[derive(Clone, Copy)]
pub struct ParsedContinue {
    pub label: Option<StringId>,
}

#[derive(Clone, Copy)]
pub struct ParsedTypeHint {
    pub inner: ParsedExprId,
    pub ty: ParsedTypeExprId,
}

#[derive(Clone, Copy)]
pub struct ParsedIndex {
    pub base: ParsedExprId,
    pub elements: AstSlice<ParsedExprId>,
}

impl ParsedExpr {
    pub fn is_literal(e: &ParsedExpr) -> bool {
        matches!(e, ParsedExpr::Literal(_))
    }
    pub fn expect_literal(&self) -> &ParsedLiteral {
        match self {
            ParsedExpr::Literal(lit) => lit,
            _ => panic!("expected literal"),
        }
    }
    pub fn as_match(&self) -> Option<&ParsedMatch> {
        if let Self::Match(v) = self { Some(v) } else { None }
    }

    #[track_caller]
    pub fn expect_lambda(&self) -> &ParsedLambda {
        match self {
            ParsedExpr::Lambda(c) => c,
            _ => panic!("expected lambda"),
        }
    }

    pub fn expect_variable(&self) -> &ParsedVariable {
        match self {
            ParsedExpr::Variable(var) => var,
            _ => panic!("expected variable"),
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct ParsedStructPattern {
    pub fields: AstSlice<(StringId, ParsedPatternId)>,
    pub all_fields: bool,
    pub span: Span,
}

#[derive(Debug, Clone, Copy)]
pub struct ParsedSumPattern {
    pub sum_name: Option<StringId>,
    pub variant_name: StringId,
    pub payload_pattern: Option<ParsedPatternId>,
    pub span: Span,
}

#[derive(Debug, Clone, Copy)]
pub struct ParsedReferencePattern {
    pub inner: ParsedPatternId,
    pub span: Span,
}

#[derive(Debug, Clone, Copy)]
pub struct ParsedTypePattern {
    pub inner: ParsedPatternId,
    pub type_expr: ParsedTypeExprId,
    pub span: Span,
}

#[derive(Debug, Clone, Copy)]
pub enum ParsedPattern {
    Literal(ParsedExprId),
    Variable(StringId, Span),
    Struct(ParsedStructPattern),
    Sum(ParsedSumPattern),
    Wildcard(Span),
    Reference(ParsedReferencePattern),
    Type(ParsedTypePattern),
}

#[derive(Debug, Clone, Copy)]
pub struct AssignStmt {
    pub lhs: ParsedExprId,
    pub rhs: ParsedExprId,
    pub span: Span,
}

#[derive(Debug, Clone, Copy)]
pub struct ParsedIfExpr {
    pub cond: ParsedExprId,
    pub cons: ParsedExprId,
    pub alt: Option<ParsedExprId>,
    pub is_static: bool,
}

#[derive(Debug, Clone, Copy)]
pub struct ParsedWhileExpr {
    pub label: Option<StringId>,
    pub cond: ParsedExprId,
    pub body: ParsedBlock,
}

#[derive(Debug, Clone, Copy)]
pub struct ParsedLoopExpr {
    pub label: Option<StringId>,
    pub body: ParsedBlock,
}

#[derive(Debug, Clone, Copy)]
pub struct ParsedFor {
    pub inner: AstHandle<ForExpr>,
}

#[derive(Debug, Clone, Copy)]
pub struct ForExpr {
    pub label: Option<StringId>,
    pub iterable_expr: ParsedExprId,
    /// Must be a variable expr
    pub binding: Option<ParsedExprId>,
    pub body_block: ParsedBlock,
    pub is_static: bool,
}

#[derive(Debug, Clone, Copy)]
pub struct UseStmt {
    pub use_id: ParsedUseId,
}

#[derive(Debug, Clone, Copy)]
pub struct ParsedRequire {
    pub condition_expr: ParsedExprId,
    pub else_body: Option<ParsedExprId>,
    pub span: Span,
}

#[derive(Clone, Copy)]
pub enum ParsedStmt {
    Use(UseStmt),                 // use core/list/new as foo
    Let(ParsedLet),               // let x = 42
    Require(ParsedRequire),       // require x is .Some(foo) else crash()
    Assign(AssignStmt),           // x = 42, a.b.c = 42
    Defer(ParsedDefer),           // defer arena.reset()
    LoneExpression(ParsedExprId), // println("asdfasdf")
}
static_assert_size!(ParsedStmt, 36);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ParsedBlockKind {
    FunctionBody,
    LexicalBlock,
    LoopBody,
}

#[derive(Debug, Clone)]
pub struct ParsedBlock {
    pub stmts: AstSlice<ParsedStmtId>,
    pub kind: ParsedBlockKind,
    pub span: Span,
}
impl_copy_if_small!(20, ParsedBlock);

#[derive(Debug, Clone, Copy)]
pub struct StructTypeField {
    pub name: StringId,
    pub name_span: Span,
    pub type_expr: ParsedTypeExprId,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ParsedRecordKind {
    Struct,
    Union,
    Packed,
}

impl ParsedRecordKind {
    pub fn kind_name(&self) -> &'static str {
        match self {
            ParsedRecordKind::Struct => "struct",
            ParsedRecordKind::Union => "union",
            ParsedRecordKind::Packed => "packed",
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct StructType {
    pub fields: AstSlice<StructTypeField>,
    pub span: Span,
    pub record_kind: ParsedRecordKind,
}

#[derive(Clone, Copy)]
pub struct TypeApplication {
    pub name: QIdent,
    pub args: AstSlice<NamedTypeArg>,
    pub span: Span,
}

#[derive(Debug, Clone, Copy)]
pub struct ParsedOptional {
    pub base: ParsedTypeExprId,
    pub span: Span,
}

#[derive(Debug, Clone, Copy)]
pub struct ParsedReference {
    pub base: ParsedTypeExprId,
    pub span: Span,
}

#[derive(Clone, Copy)]
pub struct ParsedSumTypeVariant {
    pub tag_name: StringId,
    pub payload: Option<ParsedTypeExprId>,
    pub explicit_value: Option<ParsedVariantValue>,
    pub name_span: Span,
}

#[derive(Clone, Copy)]
pub enum ParsedVariantValue {
    Int(ParsedIntLiteral),
    Null,
}

#[derive(Clone, Copy)]
pub struct ParsedSumType {
    pub variants: AstSlice<ParsedSumTypeVariant>,
    pub tag_type: Option<ParsedTypeExprId>,
    pub partial: bool,
    pub span: Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TypeMemberAccessKind {
    Dot,
    Colon,
}

#[derive(Debug, Clone, Copy)]
pub struct ParsedMemberAccess {
    pub base: ParsedTypeExprId,
    pub member_kind: TypeMemberAccessKind,
    pub member_name: StringId,
    pub span: Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
#[repr(u8)]
pub enum NumericWidth {
    B8,
    B16,
    B32,
    B64,
}

impl NumericWidth {
    pub const fn bits(&self) -> u8 {
        match self {
            NumericWidth::B8 => 8,
            NumericWidth::B16 => 16,
            NumericWidth::B32 => 32,
            NumericWidth::B64 => 64,
        }
    }

    pub fn bytes(&self) -> usize {
        match self {
            NumericWidth::B8 => 1,
            NumericWidth::B16 => 2,
            NumericWidth::B32 => 4,
            NumericWidth::B64 => 8,
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct ParsedFunctionType {
    pub params: AstSlice<ParsedTypeExprId>,
    pub return_type: Option<ParsedTypeExprId>,
    pub span: Span,
}

#[derive(Debug, Clone, Copy)]
pub struct ParsedTypeOf {
    pub target_expr: ParsedExprId,
    pub span: Span,
}

#[derive(Debug, Clone, Copy)]
pub struct SomeQuantifier {
    pub inner_type_expr: ParsedTypeExprId,
    pub span: Span,
}

#[derive(Debug, Clone, Copy)]
pub struct ParsedStaticFamilyTypeExpr {
    pub family_type_expr: ParsedTypeExprId,
    pub span: Span,
}

#[derive(Clone, Copy)]
pub enum ParsedTypeExpr {
    Builtin(Span),
    Struct(StructType),
    TypeApplication(TypeApplication),
    Optional(ParsedOptional),
    Reference(ParsedReference),
    Sum(ParsedSumType),
    MemberAccess(ParsedMemberAccess),
    Function(ParsedFunctionType),
    TypeOf(ParsedTypeOf),
    SomeQuant(SomeQuantifier),
    Static(ParsedStaticFamilyTypeExpr),
    StaticLiteral(ParsedLiteral, Span),
    /// `#type <expr>`. the user is saying 'run this expression at compile-time and
    /// the output will be a type'. This is how you turn a type id value into a type expr,
    /// and also how you invoke tlp (type-level programming functionality like make-struct
    ExecStatic(ExecStaticTypeExpr),
}

impl ParsedTypeExpr {
    #[inline]
    pub fn get_span(&self) -> Span {
        match self {
            ParsedTypeExpr::Builtin(span) => *span,
            ParsedTypeExpr::Struct(struc) => struc.span,
            ParsedTypeExpr::TypeApplication(app) => app.span,
            ParsedTypeExpr::Optional(opt) => opt.span,
            ParsedTypeExpr::Reference(r) => r.span,
            ParsedTypeExpr::Sum(e) => e.span,
            ParsedTypeExpr::MemberAccess(a) => a.span,
            ParsedTypeExpr::Function(f) => f.span,
            ParsedTypeExpr::TypeOf(tof) => tof.span,
            ParsedTypeExpr::SomeQuant(q) => q.span,
            ParsedTypeExpr::Static(s) => s.span,
            ParsedTypeExpr::StaticLiteral(_, span) => *span,
            ParsedTypeExpr::ExecStatic(es) => es.span,
        }
    }
}

#[derive(Clone, Copy)]
pub struct ParsedTypeParam {
    pub name: StringId,
    pub constraints: MSlice<ParsedTypeConstraintExpr, ParsedProgram>,
    pub span: Span,
}

impl ParsedTypeParam {}

#[derive(Clone, Copy)]
pub enum ParsedTypeConstraintExpr {
    Ability(TypeApplication),
    Static(ParsedTypeExprId),
    Predicate(QIdent),
}

impl ParsedTypeConstraintExpr {
    pub fn single_static_constraint_or_fail(
        mem: &kmem::Mem<ParsedProgram>,
        constraints: MSlice<ParsedTypeConstraintExpr, ParsedProgram>,
    ) -> Result<Option<ParsedTypeExprId>, &'static str> {
        let mut constraint: Option<ParsedTypeExprId> = None;
        for c in mem.getn(constraints) {
            if let ParsedTypeConstraintExpr::Static(s) = c {
                match &constraint {
                    None => constraint = Some(*s),
                    Some(_) => {
                        return Err("Type parameter has more than one static constraint");
                    }
                }
            }
        }
        Ok(constraint)
    }
}

#[derive(Clone, Copy)]
pub struct ParsedTypeConstraint {
    pub name: StringId,
    pub constraint_expr: ParsedTypeConstraintExpr,
    pub span: Span,
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Inlining {
    Auto,
    Always,
    Never,
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum TestRuns {
    Both,
    Static,
    Runtime,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ParsedBuiltin {
    ByName,
    Llvm(StringId),
}

#[derive(Clone, Copy)]
pub struct ParsedFunction {
    pub name: StringId,
    pub type_params: AstSlice<ParsedTypeParam>,
    pub params: AstSlice<ParsedFnParam>,
    pub ret_type: Option<ParsedTypeExprId>,
    pub body: Option<ParsedExprId>,
    pub signature_span: Span,
    pub span: Span,
    pub name_span: Span,
    pub linkage: Linkage,
    pub builtin: Option<ParsedBuiltin>,
    pub is_native: bool,
    pub inlining: Inlining,
    pub is_cold: bool,
    pub test: Option<TestRuns>,
    pub compiler_debug: bool,
    pub additional_where_constraints: AstSlice<ParsedTypeConstraint>,
    pub compile_condition: Option<ParsedExprId>,
    pub id: ParsedFunctionId,

    pub typer_state: typer::DeclareOutcome<typer::FunctionId>,
}

#[derive(Clone, Copy)]
pub struct ParsedMacro {
    pub name: StringId,
    pub params: AstSlice<ParsedFnParam>,
    pub type_params: AstSlice<ParsedTypeParam>,
    pub body: ParsedExprId,
    pub signature_span: Span,
    pub span: Span,
    pub name_span: Span,
    pub compile_condition: Option<ParsedExprId>,
    pub id: ParsedMacroId,
    pub typer_state: typer::DeclareOutcome<typer::FunctionId>,
}

#[derive(Clone, Copy)]
pub struct ParsedFnParam {
    pub name: StringId,
    pub type_expr: ParsedTypeExprId,
    pub span: Span,
    pub modifiers: FnArgDefModifiers,
}

#[derive(Debug, Clone, Copy)]
pub struct FnArgDefModifiers(u8);
impl FnArgDefModifiers {
    pub fn new(context: bool) -> Self {
        let mut s = Self(0);
        if context {
            s.set_context();
        }
        s
    }

    #[inline]
    pub fn set_context(&mut self) {
        self.0 |= 1;
    }

    #[inline]
    pub fn is_context(&self) -> bool {
        self.0 & 1 != 0
    }
}

#[derive(Clone, Copy)]
pub struct ParsedGlobal {
    pub name: StringId,
    pub type_expr: ParsedTypeExprId,
    pub value_expr: Option<ParsedExprId>,
    pub name_span: Span,
    pub span: Span,
    pub id: ParsedGlobalId,
    pub linkage: Linkage,
    pub is_thread_local: bool,
    pub is_mutable: bool,
    pub compile_condition: Option<ParsedExprId>,

    pub typer_state: typer::DeclareOutcome<typer::TypedGlobalId>,
}

#[derive(Debug, Clone, Copy)]
pub struct ParsedTypeDefnFlags(u32);
impl ParsedTypeDefnFlags {
    pub fn new(alias: bool) -> Self {
        let mut s = Self(0);
        if alias {
            s.set_alias();
        }
        s
    }

    pub fn set_alias(&mut self) {
        self.0 |= 1;
    }

    pub fn is_alias(&self) -> bool {
        self.0 & 1 != 0
    }
}

#[derive(Clone, Copy)]
pub struct ParsedTypeDefn {
    pub name: StringId,
    pub value_expr: ParsedTypeExprId,
    pub type_params: MSlice<ParsedTypeParam, ParsedProgram>,
    pub span: Span,
    pub name_span: Span,
    pub id: ParsedTypeDefnId,
    pub flags: ParsedTypeDefnFlags,
    pub compile_condition: Option<ParsedExprId>,

    pub typer_state: typer::DeclareOutcome<typer::types::TypeId>,
}

#[derive(Clone, Copy)]
pub struct ParsedAbilityParameter {
    pub name: StringId,
    pub is_impl_param: bool,
    pub constraints: MSlice<ParsedTypeConstraintExpr, ParsedProgram>,
    pub span: Span,
}

#[derive(Clone, Copy)]
pub struct ParsedAbility {
    pub name: StringId,
    pub functions: AstSlice<ParsedFunctionId>,
    pub name_span: Span,
    pub span: Span,
    pub params: AstSlice<ParsedAbilityParameter>,
    pub id: ParsedAbilityId,
    pub compile_condition: Option<ParsedExprId>,
    pub typer_state: typer::DeclareOutcome<typer::AbilityId>,
}

#[derive(Clone, Copy)]
pub struct ParsedAbilityImplementation {
    pub ability_expr: TypeApplication,
    pub generic_impl_params: AstSlice<ParsedTypeParam>,
    pub self_type: ParsedTypeExprId,
    pub functions: AstSlice<ParsedFunctionId>,
    pub id: ParsedAbilityImplId,
    pub span: Span,
    pub compile_condition: Option<ParsedExprId>,
    pub typer_state: typer::DeclareOutcome<typer::AbilityImplId>,
}

#[derive(Clone, Copy)]
pub struct ParsedNamespace {
    pub name: StringId,
    pub definitions: kmem::MList<ParsedId, ParsedProgram>,
    pub id: ParsedNamespaceId,
    pub name_span: Span,
    pub span: Span,
    pub is_type_companion: bool,
    /// `ns(lib("uv")) uv`: default provider for externs in this namespace
    pub extern_provider: Option<ExternProvider>,
    pub reload: bool,
    pub compile_condition: Option<ParsedExprId>,
    pub typer_state: typer::DeclareOutcome<typer::NamespaceId>,
}

impl ParsedNamespace {
    pub fn empty(name: StringId) -> Self {
        ParsedNamespace {
            name,
            definitions: kmem::MList::empty(),
            id: ParsedNamespaceId::PENDING,
            name_span: Span::NONE,
            span: Span::NONE,
            is_type_companion: false,
            extern_provider: None,
            reload: false,
            compile_condition: None,
            typer_state: typer::DeclareOutcome::Parsed,
        }
    }
}

fn id_key(id: ParsedExprId) -> std::num::NonZeroU32 {
    id.into()
}

pub struct ParsedExpressionPool {
    expressions: VPool<ParsedExpr, ParsedExprId>,
    spans: VPool<Span, ParsedExprId>,
    /// sorted for binary search
    debug_exprs: Vec<ParsedExprId>,
}
impl ParsedExpressionPool {
    pub fn advise_additional_bytes(&mut self, bytes: usize) {
        self.expressions.advise_additional_bytes(bytes);
    }

    pub fn make() -> Self {
        ParsedExpressionPool {
            expressions: VPool::make("parsed_expr"),
            spans: VPool::make("parsed_expr_spans"),
            debug_exprs: Vec::new(),
        }
    }

    pub fn set_debug(&mut self, id: ParsedExprId) {
        if let Err(i) = self.debug_exprs.binary_search_by_key(&id_key(id), |e| id_key(*e)) {
            self.debug_exprs.insert(i, id);
        }
    }

    pub fn is_debug(&self, id: ParsedExprId) -> bool {
        self.debug_exprs.binary_search_by_key(&id_key(id), |e| id_key(*e)).is_ok()
    }

    pub fn add(&mut self, expression: ParsedExpr, span: Span) -> ParsedExprId {
        let id = self.expressions.add(expression);
        let span_slot = self.spans.add(span);
        debug_assert_eq!(id, span_slot);
        id
    }

    pub fn get(&self, id: ParsedExprId) -> &ParsedExpr {
        self.expressions.get(id)
    }

    pub fn skip_type_hint(&self, mut id: ParsedExprId) -> ParsedExprId {
        while let ParsedExpr::TypeHint(th) = self.expressions.get(id) {
            id = th.inner;
        }
        id
    }

    pub fn get_opt(&self, id: ParsedExprId) -> Option<&ParsedExpr> {
        self.expressions.get_opt(id)
    }

    pub fn get_span(&self, id: ParsedExprId) -> Span {
        *self.spans.get(id)
    }

    pub fn bytes_used(&self) -> usize {
        self.expressions.bytes_used() + self.spans.bytes_used()
    }

    pub fn set_span(&mut self, id: ParsedExprId, span: Span) {
        *self.spans.get_mut(id) = span
    }

    pub fn count(&self) -> usize {
        self.expressions.len()
    }
}

pub struct ParsedTypeExpressionPool {
    type_expressions: VPool<ParsedTypeExpr, ParsedTypeExprId>,
}
impl ParsedTypeExpressionPool {
    pub fn bytes_used(&self) -> usize {
        self.type_expressions.bytes_used()
    }

    fn new() -> Self {
        ParsedTypeExpressionPool { type_expressions: VPool::make("parsed_type_expr") }
    }

    pub fn add(&mut self, expression: ParsedTypeExpr) -> ParsedTypeExprId {
        self.type_expressions.add(expression)
    }
    pub fn get(&self, id: ParsedTypeExprId) -> &ParsedTypeExpr {
        self.type_expressions.get(id)
    }
    pub fn iter(&self) -> impl Iterator<Item = &ParsedTypeExpr> {
        self.type_expressions.iter()
    }
}

#[derive(Debug, Default, Clone)]
pub struct SourceFiles {
    sources: Vec<SourceFile>,
}

impl SourceFiles {
    pub fn add_file(&mut self, mut source: SourceFile) -> FileId {
        let id = self.next_file_id();
        source.file_id = id;
        source.base = match self.sources.last() {
            None => 1,
            Some(prev) => prev
                .base
                .checked_add(prev.content.len())
                .and_then(|end| end.checked_add(1))
                .unwrap_or_else(|| panic!("source positions exceed u32::MAX")),
        };
        self.sources.push(source);
        id
    }

    pub fn file_of(&self, global_start: u32) -> FileId {
        self.sources.partition_point(|s| s.base <= global_start).saturating_sub(1) as FileId
    }

    pub fn contains_span(&self, span: Span) -> bool {
        if span.global_start == 0 {
            return false;
        }
        let source = self.get(self.file_of(span.global_start));
        span.end() <= source.base + source.content.len()
    }

    pub fn get_main(&self) -> &SourceFile {
        &self.sources[0]
    }

    pub fn get(&self, file_id: FileId) -> &SourceFile {
        &self.sources[file_id as usize]
    }

    pub fn get_mut(&mut self, file_id: FileId) -> &mut SourceFile {
        &mut self.sources[file_id as usize]
    }

    pub fn get_line_for_span_start(&self, mem: &Mem, span: Span) -> Option<Line> {
        self.source_by_span(span).get_line_for_span_start(mem, span)
    }

    pub fn get_lines_for_span(&self, mem: &Mem, span: Span) -> Option<(Line, Line)> {
        self.source_by_span(span).get_lines_for_span(mem, span)
    }

    pub fn get_span_content<'m>(&self, mem: &'m Mem, span: Span) -> &'m str {
        self.source_by_span(span).get_span_content(mem, span)
    }

    pub fn source_by_span(&self, span: Span) -> &SourceFile {
        self.get(self.file_of(span.global_start))
    }

    pub fn find_by_path(&self, path: StringId) -> Option<FileId> {
        for (id, source) in self.iter() {
            if source.file_path == path {
                return Some(id);
            }
        }
        None
    }

    pub fn iter(&self) -> impl Iterator<Item = (FileId, &SourceFile)> {
        self.sources.iter().map(|source| (source.file_id, source))
    }

    fn next_file_id(&self) -> FileId {
        self.sources.len() as u32
    }

    pub fn len(&self) -> usize {
        self.sources.len()
    }
}

pub(crate) type AstSlice<T> = MSlice<T, ParsedProgram>;
pub(crate) type AstList<T> = List<T, ParsedProgram>;
pub(crate) type AstHandle<T> = Handle<T, ParsedProgram>;

#[derive(Clone, Copy)]
pub enum SemanticTokenKind {
    Type,
    Variable,
    Property,
    EnumMember,
    String,
    Keyword,
    Function,
    Namespace,
    Operator,
    Comment,
}
#[derive(Clone, Copy)]
pub struct SemanticToken {
    pub span: Span,
    pub kind: SemanticTokenKind,
    pub mods: u8,
}
impl SemanticToken {
    pub const DECLARATION: u8 = 1 << 0;
    pub const DEFINITION: u8 = 1 << 1;
    pub const READONLY: u8 = 1 << 2;
    pub const STATIC: u8 = 1 << 3;
    pub const MODIFICATION: u8 = 1 << 4;
    pub const COMPTIME: u8 = 1 << 5;
}

pub fn add_semantic_token(ast: &mut ParsedProgram, token: SemanticToken) {
    let file_id = ast.sources.file_of(token.span.global_start);
    ast.sources.get_mut(file_id).semantic_tokens.push_grow(&mut ast.mem, token)
}

pub struct ParsedTmp;
pub struct ParsedProgram {
    pub name_id: StringId,
    pub functions: VPool<ParsedFunction, ParsedFunctionId>,
    pub macros: VPool<ParsedMacro, ParsedMacroId>,
    pub globals: VPool<ParsedGlobal, ParsedGlobalId>,
    pub type_defns: VPool<ParsedTypeDefn, ParsedTypeDefnId>,
    pub namespaces: VPool<ParsedNamespace, ParsedNamespaceId>,
    pub abilities: VPool<ParsedAbility, ParsedAbilityId>,
    pub ability_impls: VPool<ParsedAbilityImplementation, ParsedAbilityImplId>,
    pub sources: SourceFiles,
    pub idents: IdentPool,
    pub exprs: ParsedExpressionPool,
    pub type_exprs: ParsedTypeExpressionPool,
    pub patterns: VPool<ParsedPattern, ParsedPatternId>,
    pub stmts: VPool<ParsedStmt, ParsedStmtId>,
    pub uses: VPool<ParsedUse, ParsedUseId>,
    pub errors: Vec<ParseError>,
    pub collect_semantic_tokens: bool,

    pub mem: kmem::Mem<ParsedProgram>,
    pub tmp: kmem::Mem<ParsedTmp>,
}

#[cfg(feature = "lsp")]
unsafe impl Sync for ParsedProgram {}
#[cfg(feature = "lsp")]
unsafe impl Send for ParsedProgram {}

impl ParsedProgram {
    pub fn make() -> ParsedProgram {
        let mut mem = kmem::Mem::make();
        let idents = IdentPool::make(&mut mem);

        ParsedProgram {
            name_id: StringId::PENDING,
            functions: VPool::make("functions"),
            macros: VPool::make("macros"),
            globals: VPool::make("parsed_globals"),
            type_defns: VPool::make("parsed_type_defn"),
            namespaces: VPool::make("parsed_namespaces"),
            abilities: VPool::make("parsed_abilities"),
            ability_impls: VPool::make("parsed_ability_impls"),
            sources: SourceFiles::default(),
            idents,
            exprs: ParsedExpressionPool::make(),
            type_exprs: ParsedTypeExpressionPool::new(),
            patterns: VPool::make("parsed_patterns"),
            stmts: VPool::make("parsed_stmts"),
            uses: VPool::make("parsed_uses"),
            errors: Vec::new(),
            collect_semantic_tokens: cfg!(feature = "lsp"),

            mem,
            tmp: kmem::Mem::make(),
        }
    }

    pub fn set_name(&mut self, name: &str) {
        let name_id = self.idents.intern(name);
        self.name_id = name_id;
    }

    pub fn name_str(&self) -> &str {
        self.idents.get_string(self.name_id)
    }

    pub fn snap(&self, w: &mut crate::snap::SnapWriter) {
        let ParsedProgram {
            name_id,
            functions,
            macros,
            globals,
            type_defns,
            namespaces,
            abilities,
            ability_impls,
            sources,
            idents,
            exprs,
            type_exprs,
            patterns,
            stmts,
            uses,
            errors,
            collect_semantic_tokens: _,
            mem,
            tmp,
        } = self;
        w.write_section("ast");
        mem.snap(w);
        w.write_t(name_id);
        functions.snap(w);
        macros.snap(w);
        globals.snap(w);
        type_defns.snap(w);
        namespaces.snap(w);
        abilities.snap(w);
        ability_impls.snap(w);
        w.write_slice(&sources.sources);
        idents.snap(w);
        exprs.expressions.snap(w);
        exprs.spans.snap(w);
        w.write_slice(&exprs.debug_exprs);
        type_exprs.type_expressions.snap(w);
        patterns.snap(w);
        stmts.snap(w);
        uses.snap(w);
        // Snapshots are only taken of successfully-compiled module boundaries
        assert!(errors.is_empty(), "cannot snapshot a ParsedProgram with parse errors");
        let _ = tmp;
    }

    pub fn restore(r: &mut crate::snap::SnapReader) -> ParsedProgram {
        r.section("ast");
        let mut ast = ParsedProgram::make();
        ast.mem.restore(r);
        ast.name_id = r.read_t();
        ast.functions.restore(r);
        ast.macros.restore(r);
        ast.globals.restore(r);
        ast.type_defns.restore(r);
        ast.namespaces.restore(r);
        ast.abilities.restore(r);
        ast.ability_impls.restore(r);
        ast.sources.sources = r.read_vec();
        ast.idents.restore(r);
        ast.exprs.expressions.restore(r);
        ast.exprs.spans.restore(r);
        ast.exprs.debug_exprs = r.read_vec();
        ast.type_exprs.type_expressions.restore(r);
        ast.patterns.restore(r);
        ast.stmts.restore(r);
        ast.uses.restore(r);
        ast.errors = Vec::new();
        ast
    }

    pub fn get_span_content(&self, span: Span) -> &str {
        self.sources.get_span_content(&self.mem, span)
    }

    pub fn get_function(&self, id: ParsedFunctionId) -> &ParsedFunction {
        self.functions.get(id)
    }

    pub fn add_function(&mut self, mut function: ParsedFunction) -> ParsedFunctionId {
        let id = self.functions.next_id();
        function.id = id;
        self.functions.add_expected_id(function, id);
        id
    }

    pub fn get_macro(&self, id: ParsedMacroId) -> &ParsedMacro {
        self.macros.get(id)
    }

    pub fn add_macro(&mut self, mut makro: ParsedMacro) -> ParsedMacroId {
        let id = self.macros.next_id();
        makro.id = id;
        self.macros.add_expected_id(makro, id);
        id
    }

    pub fn add_namespace(&mut self, mut namespace: ParsedNamespace) -> ParsedNamespaceId {
        let id = self.namespaces.next_id();
        namespace.id = id;
        self.namespaces.add_expected_id(namespace, id);
        id
    }

    pub fn get_pattern_span(&self, id: ParsedPatternId) -> Span {
        match self.patterns.get(id) {
            ParsedPattern::Literal(literal_id) => self.exprs.get_span(*literal_id),
            ParsedPattern::Sum(sum_pattern) => sum_pattern.span,
            ParsedPattern::Variable(_var_pattern, span) => *span,
            ParsedPattern::Struct(struct_pattern) => struct_pattern.span,
            ParsedPattern::Wildcard(span) => *span,
            ParsedPattern::Reference(r) => r.span,
            ParsedPattern::Type(t) => t.span,
        }
    }

    pub fn get_stmt_span(&self, stmt: ParsedStmtId) -> Span {
        match self.stmts.get(stmt) {
            ParsedStmt::Use(u) => self.uses.get(u.use_id).span,
            ParsedStmt::Let(v) => v.span,
            ParsedStmt::Require(g) => g.span,
            ParsedStmt::Assign(a) => a.span,
            ParsedStmt::Defer(d) => d.span,
            ParsedStmt::LoneExpression(expr_id) => self.exprs.get_span(*expr_id),
        }
    }

    pub fn get_global(&self, id: ParsedGlobalId) -> &ParsedGlobal {
        self.globals.get(id)
    }

    pub fn add_global(&mut self, mut global: ParsedGlobal) -> ParsedGlobalId {
        let id = self.globals.next_id();
        global.id = id;
        self.globals.add_expected_id(global, id)
    }

    pub fn get_ability(&self, id: ParsedAbilityId) -> &ParsedAbility {
        self.abilities.get(id)
    }

    pub fn add_ability(&mut self, mut ability: ParsedAbility) -> ParsedAbilityId {
        let id = self.abilities.next_id();
        ability.id = id;
        self.abilities.add(ability);
        id
    }

    pub fn get_ability_impl(&self, id: ParsedAbilityImplId) -> &ParsedAbilityImplementation {
        self.ability_impls.get(id)
    }

    pub fn add_ability_impl(
        &mut self,
        mut ability_impl: ParsedAbilityImplementation,
    ) -> ParsedAbilityImplId {
        let id = self.ability_impls.next_id();
        ability_impl.id = id;
        self.ability_impls.add(ability_impl);
        id
    }

    pub fn get_type_defn(&self, id: ParsedTypeDefnId) -> &ParsedTypeDefn {
        self.type_defns.get(id)
    }

    pub fn add_type_defn(&mut self, mut type_defn: ParsedTypeDefn) -> ParsedTypeDefnId {
        let id = self.type_defns.next_id();
        type_defn.id = id;
        self.type_defns.add_expected_id(type_defn, id);
        id
    }

    pub fn get_root_namespace(&self) -> &ParsedNamespace {
        self.namespaces.get(ParsedNamespaceId::ONE)
    }

    pub fn get_type_expr_span(&self, type_expression_id: ParsedTypeExprId) -> Span {
        self.type_exprs.get(type_expression_id).get_span()
    }

    pub fn get_span_for_maybe_id(&self, parsed_id: Option<ParsedId>) -> Span {
        match parsed_id {
            Some(parsed_id) => self.get_span_for_id(parsed_id),
            None => Span::NONE,
        }
    }

    pub fn get_lines_for_span(&self, span: Span) -> Option<(Line, Line)> {
        self.sources.get_lines_for_span(&self.mem, span)
    }

    pub fn get_span_for_id(&self, parsed_id: ParsedId) -> Span {
        match parsed_id {
            ParsedId::Use(id) => self.uses.get(id).span,
            ParsedId::Function(id) => self.get_function(id).name_span,
            ParsedId::Macro(id) => self.get_macro(id).name_span,
            ParsedId::Namespace(ns) => self.namespaces.get(ns).name_span,
            ParsedId::Global(id) => self.get_global(id).span,
            ParsedId::Ability(id) => self.get_ability(id).name_span,
            ParsedId::AbilityImpl(id) => self.get_ability_impl(id).span,
            ParsedId::TypeDefn(id) => self.get_type_defn(id).name_span,
            ParsedId::Expression(id) => self.exprs.get_span(id),
            ParsedId::TypeExpression(id) => self.get_type_expr_span(id),
            ParsedId::Pattern(id) => self.get_pattern_span(id),
            ParsedId::StaticDefn(id) => self.exprs.get_span(id),
        }
    }
}

pub type ParseResult<A> = anyhow::Result<A, ParseError>;

#[derive(Debug, Clone)]
pub enum ParseError {
    Parse { message: String, kind: TokenKind, span: Span },
    Lex { message: String, span: Span },
}

impl ParseError {
    pub fn message(&self) -> &str {
        match self {
            ParseError::Lex { message, .. } => message,
            ParseError::Parse { message, .. } => message,
        }
    }

    pub fn span(&self) -> Span {
        match self {
            ParseError::Lex { span, .. } | ParseError::Parse { span, .. } => *span,
        }
    }
}

impl Display for ParseError {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self {
            ParseError::Lex { message, .. } => {
                write!(f, "LexError: {}", message)
            }
            ParseError::Parse { message, kind, .. } => {
                write!(f, "ParseError: {}, at {}", message, kind)
            }
        }
    }
}
impl std::error::Error for ParseError {}

pub fn print_error(module: &ParsedProgram, parse_error: &ParseError) {
    let mut stderr = std::io::stderr();
    let use_color = stderr.is_terminal();

    match parse_error {
        ParseError::Lex { message, span } => {
            write_source_location(
                &mut stderr,
                module,
                *span,
                MessageLevel::Error,
                6,
                Some(message),
                use_color,
            )
            .unwrap();
        }
        ParseError::Parse { message, kind, span } => {
            let got_str = if *kind == K::Ident {
                module.get_span_content(*span).to_string()
            } else {
                kind.to_string()
            };

            write_source_location(
                &mut stderr,
                module,
                *span,
                MessageLevel::Error,
                6,
                Some(&format!("{message} at '{}'\n", got_str)),
                use_color,
            )
            .unwrap();
            eprintln!();
        }
    }
}

pub fn write_source_location(
    w: &mut impl std::io::Write,
    ast: &ParsedProgram,
    span: Span,
    level: MessageLevel,
    context_lines: usize,
    message: Option<&str>,
    use_color: bool,
) -> std::io::Result<()> {
    use colored::*;

    let color = match level {
        MessageLevel::Error => Color::Red,
        MessageLevel::Warn => Color::Yellow,
        MessageLevel::Info => Color::Yellow,
        MessageLevel::Hint => Color::Yellow,
    };
    macro_rules! colored {
        ($e: expr) => {{ if use_color { $e.color(color) } else { $e.normal() } }};
    }
    let level_name = colored!(match level {
        MessageLevel::Error => "error",
        MessageLevel::Warn => "warning",
        MessageLevel::Info => "info",
        MessageLevel::Hint => "hint",
    });

    if span.is_none() {
        writeln!(w, "┌────────────────────────────────────────╴")?;
        writeln!(w, "{level_name}")?;
        if let Some(msg) = message {
            for msg_line in msg.lines() {
                writeln!(w, "│  {msg_line}")?;
            }
        }
        writeln!(w, "└────────────────────────────────────────╴")?;
        return Ok(());
    }
    let source = ast.sources.source_by_span(span);
    let Some(line) = source.get_line_for_span_start(&ast.mem, span) else {
        writeln!(w, "Critical Error: could not find line for span {:?}", span)?;
        return Ok(());
    };

    // If the span is longer than the line, just highlight the whole first line
    let highlight_length = if span.len > line.len { line.len as usize } else { span.len as usize };
    let thingies = "^".repeat(highlight_length).color(color);
    let column = source.local_from_global_offset(span.global_start) - line.start_char;
    let spaces = " ".repeat(column as usize);
    let line_start = line.line_index as i32 - context_lines as i32 / 2;
    let line_end = line_start + context_lines as i32;
    let arrow = colored!("->");
    writeln!(w, "┌────────────────────────────────────────╴")?;
    writeln!(
        w,
        "{}:{}:{}: {}",
        colored!(ast.idents.get_string(source.file_path)),
        line.line_index + 1,
        column,
        level_name
    )?;
    writeln!(w, "├─────")?;
    for line_index in line_start..line_end {
        if line_index >= 0 {
            if let Some(this_line) = source.get_line(&ast.mem, line_index as usize) {
                let line_content = source.get_line_content(&ast.mem, this_line);
                if line_index == line.line_index as i32 {
                    writeln!(w, "│ {arrow}{}\n│   {spaces}{thingies}", line_content).unwrap();
                } else {
                    writeln!(w, "│   {}", line_content).unwrap();
                }
            }
        }
    }
    if message.is_some() {
        writeln!(w, "├─────")?;
    } else {
        writeln!(w, "└─────")?;
    }
    if let Some(msg) = message {
        for msg_line in msg.lines() {
            writeln!(w, "│  {msg_line}")?;
        }
        writeln!(w, "└────────────────────────────────────────╴")?;
    }
    Ok(())
}

/// `len` excludes the line terminator (`\n` or `\r\n`).
#[derive(Debug, Clone, Copy)]
pub struct Line {
    pub start_char: u32,
    pub len: u32,
    pub line_index: u32,
}

impl Line {
    pub fn line_number(&self) -> u32 {
        self.line_index + 1
    }
    pub fn end_char(&self) -> u32 {
        self.start_char + self.len
    }
}

type Mem = kmem::Mem<ParsedProgram>;

#[derive(Debug, Clone, Copy)]
pub struct SourceFile {
    pub file_id: FileId,
    pub base: u32,
    pub file_path: StringId,
    content: kmem::MSlice<u8, ParsedProgram>,
    newline_positions: kmem::MSlice<u32, ParsedProgram>,
    pub trivia: kmem::MSlice<TriviaEntry, ParsedProgram>,
    pub semantic_tokens: kmem::MList<SemanticToken, ParsedProgram>,
}

pub fn newline_positions(content: &str) -> Vec<u32> {
    let mut positions = Vec::new();
    for pos in memchr::memchr_iter(b'\n', content.as_bytes()) {
        positions.push(pos as u32);
    }
    positions
}

impl SourceFile {
    pub fn make(
        mem: &mut kmem::Mem<ParsedProgram>,
        file_path: StringId,
        content: &str,
    ) -> SourceFile {
        SourceFile::make_with_newlines(mem, file_path, content, &newline_positions(content))
    }

    pub fn make_with_newlines(
        mem: &mut kmem::Mem<ParsedProgram>,
        file_path: StringId,
        content: &str,
        newline_positions: &[u32],
    ) -> SourceFile {
        SourceFile {
            file_id: 0,
            base: 0,
            file_path,
            content: mem.pushn(content.as_bytes()),
            newline_positions: mem.pushn(newline_positions),
            trivia: kmem::MSlice::empty(),
            semantic_tokens: kmem::MList::empty(),
        }
    }

    pub fn filename(&self, idents: &IdentPool) -> StringId {
        idents.intern(self.filename_str(idents))
    }

    pub fn filename_str(&self, idents: &IdentPool) -> &str {
        kpath::file_name(idents.get_string(self.file_path))
    }

    pub fn directory_str(&self, idents: &IdentPool) -> &str {
        kpath::parent(idents.get_string(self.file_path))
    }

    pub fn content(&self, mem: &Mem) -> &'static str {
        unsafe { std::str::from_utf8_unchecked(mem.getn(self.content)) }
    }

    pub fn content_len(&self) -> usize {
        self.content.len() as usize
    }

    pub fn newline_count(&self) -> usize {
        self.newline_positions.len() as usize
    }

    pub fn get_content<'m>(&self, mem: &'m Mem, start: u32, len: u32) -> &'m str {
        &self.content(mem)[start as usize..(start + len) as usize]
    }

    pub fn local_from_global_offset(&self, global_start: u32) -> u32 {
        global_start - self.base
    }

    pub fn get_span_content<'m>(&self, mem: &'m Mem, span: Span) -> &'m str {
        self.get_content(mem, self.local_from_global_offset(span.global_start), span.len)
    }

    pub fn line_count(&self, mem: &Mem) -> usize {
        let nl_count = self.newline_positions.len() as usize;
        match mem.getn_lt(self.newline_positions).last() {
            // Content ends with a newline: no line follows it
            Some(&last) if last == self.content.len() - 1 => nl_count,
            Some(_) => nl_count + 1,
            None if self.content.is_empty() => 0,
            None => 1,
        }
    }

    pub fn get_line(&self, mem: &Mem, line_index: usize) -> Option<Line> {
        let newline_positions = mem.getn_lt(self.newline_positions);
        if line_index > newline_positions.len() {
            return None;
        }
        let start = match line_index {
            0 => 0,
            i => newline_positions[i - 1] + 1,
        };
        let end = match newline_positions.get(line_index) {
            Some(&nl) if nl > start && self.content(mem).as_bytes()[nl as usize - 1] == b'\r' => {
                nl - 1
            }
            Some(&nl) => nl,
            None => self.content.len(),
        };
        Some(Line { start_char: start, len: end - start, line_index: line_index as u32 })
    }

    pub fn get_line_content<'m>(&self, mem: &'m Mem, line: Line) -> &'m str {
        self.get_content(mem, line.start_char, line.len)
    }

    pub fn get_lines_for_span(&self, mem: &Mem, span: Span) -> Option<(Line, Line)> {
        let start =
            self.get_line_for_offset(mem, self.local_from_global_offset(span.global_start))?;
        let end = self.get_line_for_offset(mem, self.local_from_global_offset(span.end()))?;
        Some((start, end))
    }

    pub fn get_line_for_offset(&self, mem: &Mem, offset: u32) -> Option<Line> {
        if offset > self.content.len() {
            return None;
        }
        // A newline belongs to the line it terminates, so the containing line
        // is the first one whose '\n' is at or after `offset`
        let line_index = mem.getn_lt(self.newline_positions).partition_point(|&nl| nl < offset);
        self.get_line(mem, line_index)
    }

    pub fn get_line_for_span_start(&self, mem: &Mem, span: Span) -> Option<Line> {
        self.get_line_for_offset(mem, self.local_from_global_offset(span.global_start))
    }
}

pub fn init_module(module_name: StringId, ast: &mut ParsedProgram) -> ParsedNamespaceId {
    let root_namespace_id = if ast.namespaces.is_empty() {
        let name = ast.idents.b.root_module_name;
        let root_ns = ParsedNamespace::empty(name);

        ast.add_namespace(root_ns)
    } else {
        ast.get_root_namespace().id
    };

    let module_namespace_id = ast.add_namespace(ParsedNamespace::empty(module_name));
    ast.namespaces
        .get_mut(root_namespace_id)
        .definitions
        .push_grow(&mut ast.mem, ParsedId::Namespace(module_namespace_id));
    module_namespace_id
}

pub struct Parser<'toks, 'module> {
    pub module_id: ModuleId,
    pub module_namespace_id: ParsedNamespaceId,
    pub ast: &'module mut ParsedProgram,
    tokens: TokenIter<'toks>,
    long_tokens: &'toks [LongToken],
    file_id: FileId,
    base: u32,
    source_text: &'static str,
    string_buffer: String,
    scratch_defns: Vec<ParsedId>,
    /// Nonzero while parsing code that executes at compile time; tokens
    /// emitted in that state carry SemanticToken::COMPTIME.
    comptime_depth: u32,
    pub completion_modifiers: Option<&'static [&'static str]>,
}

pub const FN_MODIFIERS: &[&str] = &[
    "builtin",
    "extern",
    "export",
    "lib",
    "wasm-import",
    "native",
    "inline",
    "noinline",
    "cold",
    "test",
    "test-static",
    "test-runtime",
];
const LET_MODIFIERS: &[&str] = &["context", "returned"];
const GLOBAL_MODIFIERS: &[&str] = &["mutable", "tls", "extern", "export"];
const TYPE_MODIFIERS: &[&str] = &["alias"];
const NS_MODIFIERS: &[&str] = &["lib", "wasm-import", "reload"];
const USE_MODIFIERS: &[&str] = &["expose"];

impl<'toks, 'ast> Parser<'toks, 'ast> {
    pub fn make_for_file(
        module_id: ModuleId,
        module_namespace_id: ParsedNamespaceId,
        ast: &'ast mut ParsedProgram,
        lexed: &'toks Lexed,
        file_id: FileId,
    ) -> Parser<'toks, 'ast> {
        let source = ast.sources.get(file_id);
        let base = source.base;
        let source_text = source.content(&ast.mem);
        Parser {
            module_id,
            module_namespace_id,
            ast,
            tokens: TokenIter::make(lexed),
            long_tokens: &lexed.long_tokens,
            file_id,
            base,
            source_text,
            string_buffer: String::with_capacity(1024),
            scratch_defns: Vec::with_capacity(128),
            comptime_depth: 0,
            completion_modifiers: None,
        }
    }
    pub fn parse_file_into_module(&mut self) {
        let defs = self.parse_definitions(K::Eof);
        let defs_slice = defs.as_slice(&self.ast.mem);
        let mut definitions = RawRef::from_mut(
            &mut self.ast.namespaces.get_mut(self.module_namespace_id).definitions,
        );
        definitions.extend_grow(&mut self.ast.mem, defs_slice);
    }

    fn error_here(&mut self, message: impl AsRef<str>) -> ParseError {
        let p = self.peek();
        let token = if p.kind == K::Eof { self.peek_back() } else { p };
        self.error(message, token)
    }

    pub fn expect_definition(&mut self) -> ParseResult<ParsedId> {
        let (first, second) = self.peek_two();
        let (condition, compiler_debug) = if first.kind == K::Hash {
            if second.kind == K::KeywordIf {
                self.advance_n(2);
                let condition_expr = self.expect_expression()?;
                (Some(condition_expr), self.parse_compiler_debug())
            } else {
                (None, self.parse_compiler_debug())
            }
        } else {
            (None, false)
        };

        let first = self.peek();
        let supports_debug = match first.kind {
            K::KeywordFn | K::Dollar => true,
            K::Hash => self.token_chars(self.tokens.peek_n(1)) == "meta",
            _ => false,
        };
        if compiler_debug && !supports_debug {
            return Err(self.error(
                "#debug is only supported on fn definitions, $ macro calls and #meta",
                first,
            ));
        }
        match first.kind {
            K::Hash => {
                self.advance();
                let directive = self.peek();
                match self.parse_static_expr(first, directive, condition)? {
                    Some(static_expr_id) => {
                        if compiler_debug {
                            self.ast.exprs.set_debug(static_expr_id);
                        }
                        Ok(ParsedId::StaticDefn(static_expr_id))
                    }
                    None => Err(self
                        .error_expected("a static definition (e.g. #static or #meta)", directive)),
                }
            }
            K::Dollar => {
                let dollar = first;
                self.advance();
                let call_expr = self.parse_comptime(|p| p.expect_macro_call(dollar))?;
                let span = self.extend_tok_to_here(dollar);
                let start_span = self.tok_span(dollar);
                let expr_id = self.add_expression(
                    ParsedExpr::Static(ParsedStaticExpr {
                        base_expr: call_expr,
                        kind: ParsedStaticBlockKind::MacroCall,
                        compile_condition: condition,
                        start_span,
                    }),
                    span,
                );
                if compiler_debug {
                    self.ast.exprs.set_debug(expr_id);
                }
                Ok(ParsedId::StaticDefn(expr_id))
            }
            K::KeywordUse => {
                if condition.is_some() {
                    return Err(self.error("#if is not supported on use definitions", first));
                }
                Ok(ParsedId::Use(self.expect_use()?))
            }
            K::KeywordNs => Ok(ParsedId::Namespace(self.expect_namespace(condition)?)),
            K::KeywordLet => Ok(ParsedId::Global(self.expect_global(condition)?)),
            K::KeywordFn => {
                Ok(ParsedId::Function(self.expect_function(condition, compiler_debug)?))
            }
            K::KeywordAbility => Ok(ParsedId::Ability(self.expect_ability_defn(condition)?)),
            K::KeywordImpl => Ok(ParsedId::AbilityImpl(self.expect_ability_impl(condition)?)),
            K::Ident => match self.token_chars(first) {
                "macro" => Ok(ParsedId::Macro(self.expect_macro_defn(condition)?)),
                "type" => Ok(ParsedId::TypeDefn(self.expect_type_defn(condition)?)),
                _ => Err(self.error_expected_definition(condition.is_some())),
            },
            _ => Err(self.error_expected_definition(condition.is_some())),
        }
    }

    fn error_expected_definition(&mut self, after_condition: bool) -> ParseError {
        let p = self.peek();
        let token = if p.kind == K::Eof { self.peek_back() } else { p };
        if after_condition {
            self.error_expected("a definition following #if directive", token)
        } else {
            self.error_expected("a definition", token)
        }
    }

    /// Parses a 'static expression' which is our main metaprogramming construct,
    /// Begins with #static or #meta, followed by any expression
    fn parse_static_expr(
        &mut self,
        hash_token: Token,
        maybe_directive: Token,
        condition: Option<ParsedExprId>,
    ) -> ParseResult<Option<ParsedExprId>> {
        if !maybe_directive.is_kind_nonspaced(K::Ident) {
            return Ok(None);
        }
        // typo-tolerance joke do not remove my meat
        let kind = match self.token_chars(maybe_directive) {
            "meta" | "meat" | "emat" | "mate" | "etam" | "atem" => {
                ParsedStaticBlockKind::Metaprogram
            }
            "static" => ParsedStaticBlockKind::Value,
            _ => return Ok(None),
        };
        self.advance();
        let base_expr = self.parse_comptime(|p| {
            p.emit_semantic_token(maybe_directive, SemanticTokenKind::Keyword);
            p.expect_expression()
        })?;
        let span = self.extend_tok_to_here(hash_token);
        let start_span = self.tok_span(hash_token);
        Ok(Some(self.add_expression(
            ParsedExpr::Static(ParsedStaticExpr {
                base_expr,
                kind,
                compile_condition: condition,
                start_span,
            }),
            span,
        )))
    }

    pub fn source(&self) -> &SourceFile {
        self.ast.sources.get(self.file_id)
    }

    #[inline]
    fn expect<A>(&mut self, what: &str, value: ParseResult<Option<A>>) -> ParseResult<A> {
        match value {
            Ok(None) => Err(self.error_here(format!("Expected {what}"))),
            Ok(Some(a)) => Ok(a),
            Err(e) => Err(e),
        }
    }

    fn error(&mut self, message: impl AsRef<str>, token: Token) -> ParseError {
        ParseError::Parse {
            message: message.as_ref().to_string(),
            kind: token.kind,
            span: self.tok_span(token),
        }
    }

    fn error_expected(&mut self, expected: impl AsRef<str>, token: Token) -> ParseError {
        self.error(format!("Expected {}", expected.as_ref()), token)
    }

    fn eat_modifiers(
        &mut self,
        keyword: &str,
        modifiers: &'static [&'static str],
        mut eat: impl FnMut(&mut Self, &'static str, Token) -> ParseResult<()>,
    ) -> ParseResult<()> {
        if self.maybe_consume(K::OpenParen).is_none() {
            return Ok(());
        }
        loop {
            let token = self.peek();
            let chars = self.token_chars(token);
            let is_word = token.kind == K::Ident || token.kind.is_keyword();
            let Some(modifier) = modifiers.iter().find(|m| is_word && **m == chars) else {
                if chars == typer::COMPLETION_MARKER {
                    self.completion_modifiers = Some(modifiers);
                }
                return Err(self.error_expected(
                    format!("{keyword} modifier: {}", modifiers.join(", ")),
                    token,
                ));
            };
            self.advance();
            eat(self, modifier, token)?;
            if self.maybe_consume(K::Comma).is_none() {
                break;
            }
        }
        self.expect_kind(K::CloseParen)?;
        Ok(())
    }

    fn eat_extern_provider(
        &mut self,
        modifier: &str,
        token: Token,
        provider: &mut Option<ExternProvider>,
    ) -> ParseResult<()> {
        if provider.is_some() {
            return Err(self.error_expected("a single lib or wasm-import modifier", token));
        }
        self.expect_kind(K::OpenParen)?;
        let name = self.expect_dq_ident()?;
        self.expect_kind(K::CloseParen)?;
        *provider = Some(if modifier == "lib" {
            ExternProvider::Lib(name)
        } else {
            ExternProvider::WasmImport(name)
        });
        Ok(())
    }

    fn tok_span(&self, t: Token) -> Span {
        t.span(self.base, self.long_tokens)
    }

    fn extend_token_span(&self, tok1: Token, tok2: Token) -> Span {
        self.extend_span(self.tok_span(tok1), self.tok_span(tok2))
    }

    fn extend_tok_to_here(&self, t: Token) -> Span {
        self.extend_to_here(self.tok_span(t))
    }

    fn extend_tok_span(&self, t: Token, s2: Span) -> Span {
        self.extend_span(self.tok_span(t), s2)
    }

    fn extend_span_tok(&self, s1: Span, t: Token) -> Span {
        self.extend_span(s1, self.tok_span(t))
    }

    fn extend_to_here(&self, mut span: Span) -> Span {
        let here = self.peek_back();
        if here.kind != K::Eof {
            span.extend_to(self.tok_span(here).end());
        }
        span
    }

    fn extend_span(&self, mut span1: Span, span2: Span) -> Span {
        span1.extend_to(span2.end());
        span1
    }

    fn expect_parse_pattern(&mut self) -> ParseResult<ParsedPatternId> {
        let mut pattern_id: ParsedPatternId = self.expect_pattern_base()?;
        // Loop for postfix operations
        #[allow(clippy::while_let_loop)] // Since we'll add more stuff later
        loop {
            if let Some(asterisk) = self.maybe_consume(K::Asterisk) {
                let inner_span = self.ast.get_pattern_span(pattern_id);
                let span = self.extend_span_tok(inner_span, asterisk);
                pattern_id =
                    self.ast.patterns.add(ParsedPattern::Reference(ParsedReferencePattern {
                        inner: pattern_id,
                        span,
                    }))
            } else {
                break;
            }
        }
        Ok(pattern_id)
    }

    fn expect_pattern_base(&mut self) -> ParseResult<ParsedPatternId> {
        let first = self.peek();
        if let Some(literal_id) = self.parse_literal_atom()? {
            let pattern = ParsedPattern::Literal(literal_id);
            let id = self.ast.patterns.add(pattern);
            Ok(id)
        } else if first.kind == K::Dot {
            // Struct pattern: .{ x = <pat>, y }
            let dot_token = self.tokens.next();
            self.expect_kind(K::OpenBrace)?;
            let mut fields = self.ast.mem.new_list(0);
            while self.peek_kind() != K::CloseBrace {
                let ident_token = self.expect_kind(K::Ident)?;
                let ident = self.make_ident(ident_token);
                let pattern_id = if self.maybe_consume(K::Equals).is_some() {
                    self.emit_semantic_token(ident_token, SemanticTokenKind::Property);
                    self.expect_parse_pattern()?
                } else {
                    // Assume variable binding pattern with same name as field
                    self.emit_semantic_token_mods(
                        ident_token,
                        SemanticTokenKind::Variable,
                        SemanticToken::DECLARATION,
                    );
                    let pattern = ParsedPattern::Variable(ident, self.tok_span(ident_token));
                    self.ast.patterns.add(pattern)
                };
                fields.push_grow(&mut self.ast.mem, (ident, pattern_id));
                let next = self.peek();
                if next.kind == K::Comma {
                    self.advance();
                } else if next.kind != K::CloseBrace {
                    return Err(self.error_expected("comma or close brace", next));
                }
            }
            let close_brace = self.expect_kind(K::CloseBrace)?;
            let bang = self.maybe_consume_no_whitespace(K::Bang);
            let span = self.extend_token_span(dot_token, bang.unwrap_or(close_brace));
            let pattern = ParsedStructPattern {
                fields: fields.to_slice_trim(&mut self.ast.mem),
                all_fields: bang.is_some(),
                span,
            };
            let pattern_id = self.ast.patterns.add(ParsedPattern::Struct(pattern));
            Ok(pattern_id)
        } else if first.kind == K::Colon
            || (first.kind == K::Ident
                && self.tokens.peek_n(1).is_kind_nonspaced(K::Colon)
                && self.token_chars(first) != "_")
        {
            let (sum_name, colon) = if first.kind == K::Ident {
                self.advance();
                self.emit_semantic_token(first, SemanticTokenKind::Type);
                let sum_name = self.make_ident(first);
                (Some(sum_name), self.expect_kind(K::Colon)?)
            } else {
                self.advance();
                (None, first)
            };
            let variant_name_token = self.expect_kind(K::Ident)?;
            let variant_name_ident = self.make_ident(variant_name_token);
            self.emit_semantic_token_span(
                self.extend_token_span(colon, variant_name_token),
                SemanticTokenKind::EnumMember,
            );
            // Payload patterns never cross a line break: a variant at end of
            // line is bare
            let next = self.peek();
            let (payload_pattern, span) =
                if !next.is_newline_preceded() && next.kind == K::OpenParen {
                    self.advance();
                    let payload_pattern_id = self.expect_parse_pattern()?;
                    let close_paren = self.expect_kind(K::CloseParen)?;
                    (Some(payload_pattern_id), self.extend_token_span(first, close_paren))
                } else if !next.is_newline_preceded() && self.peek_starts_quiet_payload() {
                    // Quiet payload: `:some v`, `:ok 42`
                    let payload_pattern_id = self.expect_pattern_base()?;
                    let payload_span = self.ast.get_pattern_span(payload_pattern_id);
                    (Some(payload_pattern_id), self.extend_tok_span(first, payload_span))
                } else {
                    (None, self.extend_token_span(first, variant_name_token))
                };
            let pattern_id = self.ast.patterns.add(ParsedPattern::Sum(ParsedSumPattern {
                sum_name,
                variant_name: variant_name_ident,
                payload_pattern,
                span,
            }));
            Ok(pattern_id)
        } else if first.kind == K::Ident {
            // Variable
            let (ident_token, ident) = self.expect_ident_lower()?;
            let ident_str = self.ast.idents.get_string(ident);
            match ident_str {
                "_" => {
                    let sp = self.tok_span(ident_token);
                    let pattern_id = self.ast.patterns.add(ParsedPattern::Wildcard(sp));
                    Ok(pattern_id)
                }
                "type" => {
                    self.expect_kind(K::OpenBracket)?;
                    let type_expr = self.expect_type_expression()?;
                    self.expect_kind(K::CloseBracket)?;
                    self.expect_kind(K::OpenParen)?;
                    let inner_pattern = self.expect_parse_pattern()?;
                    self.expect_kind(K::CloseParen)?;
                    let span = self.extend_tok_to_here(ident_token);
                    let pattern = ParsedPattern::Type(ParsedTypePattern {
                        inner: inner_pattern,
                        type_expr,
                        span,
                    });
                    let pattern_id = self.ast.patterns.add(pattern);
                    Ok(pattern_id)
                }
                _ => {
                    self.emit_semantic_token_mods(
                        ident_token,
                        SemanticTokenKind::Variable,
                        SemanticToken::DECLARATION,
                    );
                    let sp = self.tok_span(ident_token);
                    let pattern_id = self.ast.patterns.add(ParsedPattern::Variable(ident, sp));
                    Ok(pattern_id)
                }
            }
        } else {
            Err(self.error_expected(
                "pattern (literal, :variant, .{ struct }, binding, or _)",
                self.peek(),
            ))
        }
    }
}

impl<'toks, 'module> Parser<'toks, 'module> {
    #[inline]
    fn advance(&mut self) {
        self.tokens.advance()
    }

    #[inline]
    fn advance_n(&mut self, n: usize) {
        self.tokens.advance_n(n);
    }

    #[inline]
    pub fn peek(&self) -> Token {
        self.tokens.peek()
    }

    #[inline]
    fn peek_kind(&self) -> TokenKind {
        self.tokens.peek_kind()
    }

    #[inline]
    fn peek_kind_n(&self, n: usize) -> TokenKind {
        self.tokens.peek_kind_n(n)
    }

    fn peek_is_absolute_path(&self) -> bool {
        self.peek_kind() == K::Slash && self.tokens.peek_n(1).is_kind_nonspaced(K::Ident)
    }

    fn peek_starts_spaced_operand(&self) -> bool {
        let tok = self.peek();
        let is_sign = tok.kind == K::Minus
            && (tok.is_newline_preceded()
                || (tok.is_whitespace_preceded()
                    && !self.tokens.peek_n(1).is_whitespace_preceded()));
        is_sign
            || (self.peek_is_absolute_path()
                && (tok.is_newline_preceded() || tok.is_whitespace_preceded()))
    }

    #[inline]
    fn peek_two(&self) -> (Token, Token) {
        self.tokens.peek_two()
    }

    #[inline]
    fn peek_three(&self) -> (Token, Token, Token) {
        self.tokens.peek_three()
    }

    #[inline]
    fn peek_back(&self) -> Token {
        self.tokens.peek_back()
    }

    fn token_chars(&self, tok: Token) -> &'static str {
        let span = self.tok_span(tok);
        let start = (span.global_start - self.base) as usize;
        &self.source_text[start..start + span.len as usize]
    }

    fn parse_numeric_literal(
        &mut self,
        number_token: Token,
        is_negative: bool,
        text_span: Span,
    ) -> ParseResult<ParsedLiteral> {
        let text = self.token_chars(number_token);
        if text.contains('.') {
            return Ok(ParsedLiteral::Float { text_span });
        }
        let mut number_len = text.len();
        for (index, b) in text.bytes().enumerate() {
            if !(b.is_ascii_hexdigit() || b == b'_' || b == b'x' || b == b'o') {
                number_len = index;
                break;
            }
        }
        let (number, suffix_text) = text.split_at(number_len);
        let suffix = match suffix_text {
            "" => None,
            "u8" => Some(IntegerType::U8),
            "u16" => Some(IntegerType::U16),
            "u32" => Some(IntegerType::U32),
            "u64" | "uint" => Some(IntegerType::U64),
            "i8" => Some(IntegerType::I8),
            "i16" => Some(IntegerType::I16),
            "i32" => Some(IntegerType::I32),
            "i64" | "int" | "size" => Some(IntegerType::I64),
            _ => {
                return Err(self.error(
                    format!(
                        "Invalid integer suffix '{suffix_text}'; expected u8, u16, u32, u64, uint, i8, i16, i32, i64, int, size"
                    ),
                    number_token,
                ));
            }
        };
        let (base, base_name, digits) = if let Some(digits) = number.strip_prefix("0x") {
            (16, "hex", digits)
        } else if let Some(digits) = number.strip_prefix("0o") {
            (8, "octal", digits)
        } else if let Some(digits) = number.strip_prefix("0b") {
            (2, "binary", digits)
        } else {
            (10, "decimal", number)
        };
        let mut magnitude: u64 = 0;
        let mut has_digit = false;
        for b in digits.bytes() {
            if b == b'_' {
                continue;
            }
            let Some(digit) = (b as char).to_digit(base) else {
                return Err(self.error(
                    format!("Invalid {base_name} integer: '{}' is not a digit", b as char),
                    number_token,
                ));
            };
            let widened =
                magnitude.checked_mul(base as u64).and_then(|m| m.checked_add(digit as u64));
            let Some(widened) = widened else {
                return Err(self.error(
                    format!("Invalid {base_name} integer: too large for any integer type"),
                    number_token,
                ));
            };
            magnitude = widened;
            has_digit = true;
        }
        if !has_digit {
            return Err(self.error(format!("Invalid {base_name} integer: no digits"), number_token));
        }
        Ok(ParsedLiteral::Int(ParsedIntLiteral { magnitude, is_negative, suffix }))
    }

    fn is_zero_literal_nonspaced(&self, tok: Token) -> bool {
        tok.is_kind_nonspaced(K::Numeric) && self.token_chars(tok) == "0"
    }

    fn is_zero_or_struct_literal(&self, tok: Token) -> bool {
        tok.is_kind_nonspaced(K::OpenBrace) || self.is_zero_literal_nonspaced(tok)
    }

    fn peek_starts_nominated_literal(&self, has_type_args: bool) -> bool {
        match self.peek_kind() {
            K::Dot => {
                let sigil = self.tokens.peek_n(1);
                !self.peek().is_whitespace_preceded()
                    && (self.is_zero_or_struct_literal(sigil)
                        || has_type_args && sigil.is_kind_nonspaced(K::OpenBracket))
            }
            K::Colon => {
                !self.peek().is_whitespace_preceded()
                    && self.tokens.peek_n(1).is_kind_nonspaced(K::Ident)
            }
            _ => false,
        }
    }

    fn add_zero_literal(&mut self, span: Span) -> ParsedExprId {
        self.add_expression(ParsedExpr::Zero, span)
    }

    fn parse_nominated_literal(
        &mut self,
        first: Token,
        name: QIdent,
        type_args: AstSlice<NamedTypeArg>,
    ) -> ParseResult<ParsedExprId> {
        let type_span = self.extend_tok_to_here(first);
        let ty = self.ast.type_exprs.add(ParsedTypeExpr::TypeApplication(TypeApplication {
            name,
            args: type_args,
            span: type_span,
        }));
        self.emit_semantic_token_span(name.name_span, SemanticTokenKind::Type);
        let sigil = self.tokens.next();
        if sigil.kind == K::Colon {
            return self.parse_variant(first, sigil, Some(ty));
        }
        let next = self.peek();
        if next.kind == K::OpenBracket {
            return self.expect_list_literal(first, Some(ty));
        }
        if !self.is_zero_literal_nonspaced(next) {
            return self.expect_struct_value(first, Some(ty));
        }
        self.advance();
        let inner = self.add_zero_literal(self.extend_token_span(sigil, next));
        let span = self.extend_tok_to_here(first);
        Ok(self.add_expression(ParsedExpr::TypeHint(ParsedTypeHint { inner, ty }), span))
    }

    fn expect_list_literal(
        &mut self,
        first: Token,
        ty: Option<ParsedTypeExprId>,
    ) -> ParseResult<ParsedExprId> {
        let elements = self.expect_bracketed_elements("list elements")?;
        let span = self.extend_tok_to_here(first);
        Ok(self.add_expression(ParsedExpr::ListLiteral(ParsedListLiteral { ty, elements }), span))
    }

    fn parse_variant(
        &mut self,
        first: Token,
        colon: Token,
        ty: Option<ParsedTypeExprId>,
    ) -> ParseResult<ParsedExprId> {
        let (name_token, variant_name) = self.expect_ident()?;
        let name_span = self.extend_token_span(colon, name_token);
        self.emit_semantic_token_span(name_span, SemanticTokenKind::EnumMember);
        let payload = self.parse_variant_payload()?;
        let span = self.extend_tok_to_here(first);
        Ok(self.add_expression(
            ParsedExpr::Variant(ParsedVariant { ty, variant_name, name_span, payload }),
            span,
        ))
    }

    fn maybe_consume(&mut self, target_kind: TokenKind) -> Option<Token> {
        if self.peek_kind() != target_kind {
            return None;
        }
        let tok = self.peek();
        self.advance();
        Some(tok)
    }

    fn maybe_consume_no_whitespace(&mut self, target_kind: TokenKind) -> Option<Token> {
        if self.peek_kind() != target_kind {
            return None;
        }
        let tok = self.peek();
        if tok.is_whitespace_preceded() {
            return None;
        }
        self.advance();
        Some(tok)
    }

    fn is_after_completion_marker(&self) -> bool {
        let mut n = 1;
        loop {
            let back = self.tokens.peek_back_n(n);
            match back.kind {
                K::CloseParen | K::CloseBracket | K::CloseBrace => n += 1,
                K::Ident => return self.token_chars(back) == typer::COMPLETION_MARKER,
                _ => return false,
            }
        }
    }

    fn expect_kind(&mut self, target_token: TokenKind) -> ParseResult<Token> {
        if self.peek_kind() != target_token {
            return Err(self.error_here(format!("Expected {}", target_token)));
        }
        let tok = self.peek();
        self.advance();
        Ok(tok)
    }

    fn make_ident(&mut self, token: Token) -> StringId {
        let chars = self.token_chars(token);
        self.ast.idents.intern_mut(chars)
    }

    fn bool_literal_from_string(&self, ident: StringId) -> Option<bool> {
        let b = &self.ast.idents.b;
        if ident == b.true_ {
            Some(true)
        } else if ident == b.false_ {
            Some(false)
        } else {
            None
        }
    }

    fn make_ident_spanned(&mut self, token: Token) -> IdentSpanned {
        let ident = self.make_ident(token);
        IdentSpanned::make(ident, self.tok_span(token))
    }

    pub fn add_expression(&mut self, expression: ParsedExpr, span: Span) -> ParsedExprId {
        self.ast.exprs.add(expression, span)
    }

    pub fn get_expression(&self, id: ParsedExprId) -> &ParsedExpr {
        self.ast.exprs.get(id)
    }

    pub fn get_expression_span(&self, id: ParsedExprId) -> Span {
        self.ast.exprs.get_span(id)
    }

    #[inline]
    fn emit_semantic_token(&mut self, token: Token, kind: SemanticTokenKind) {
        self.emit_semantic_token_mods(token, kind, 0)
    }

    fn emit_semantic_token_mods(&mut self, token: Token, kind: SemanticTokenKind, mods: u8) {
        if self.ast.collect_semantic_tokens {
            let span = self.tok_span(token);
            let mods = mods | self.comptime_mod();
            add_semantic_token(self.ast, SemanticToken { span, kind, mods });
        }
    }

    fn emit_semantic_token_span(&mut self, span: Span, kind: SemanticTokenKind) {
        if self.ast.collect_semantic_tokens {
            let mods = self.comptime_mod();
            add_semantic_token(self.ast, SemanticToken { span, kind, mods });
        }
    }

    fn comptime_mod(&self) -> u8 {
        if self.comptime_depth > 0 { SemanticToken::COMPTIME } else { 0 }
    }

    /// Tokens emitted while `f` runs are marked as compile-time code.
    fn parse_comptime<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        self.comptime_depth += 1;
        let result = f(self);
        self.comptime_depth -= 1;
        result
    }

    fn semantic_token_count(&self) -> usize {
        self.ast.sources.get(self.file_id).semantic_tokens.len() as usize
    }

    fn parse_literal_atom(&mut self) -> ParseResult<Option<ParsedExprId>> {
        let first = self.peek();
        match first.kind {
            K::Char => {
                self.advance();
                let text = self.token_chars(first);
                assert!(text.starts_with('\''));
                assert!(text.ends_with('\''));
                let bytes = text.as_bytes();
                if bytes[1] == b'\\' {
                    debug_assert_eq!(bytes.len(), 4);
                    let esc_char = bytes[2];
                    let literal =
                        match CHAR_ESCAPED_CHARS.iter().find(|c| c.sentinel == esc_char as char) {
                            Some(c) => Ok(ParsedLiteral::Char(c.output)),
                            None => Err(self.error(
                                format!(
                                    "Invalid escaped char following escape sequence: {}",
                                    char::from(esc_char)
                                ),
                                first,
                            )),
                        }?;
                    let sp = self.tok_span(first);
                    Ok(Some(self.add_expression(ParsedExpr::Literal(literal), sp)))
                } else {
                    debug_assert_eq!(bytes.len(), 3);
                    let byte = bytes[1];
                    let sp = self.tok_span(first);
                    Ok(Some(
                        self.add_expression(ParsedExpr::Literal(ParsedLiteral::Char(byte)), sp),
                    ))
                }
            }
            k if k.is_string() => Ok(Some(self.expect_string()?)),
            K::Minus if self.tokens.peek_n(1).is_kind_nonspaced(K::Numeric) => {
                let second = self.tokens.peek_n(1);
                self.advance_n(2);
                let span = self.extend_token_span(first, second);
                let numeric = self.parse_numeric_literal(second, true, span)?;
                Ok(Some(self.add_expression(ParsedExpr::Literal(numeric), span)))
            }
            K::Numeric => {
                self.advance();
                let sp = self.tok_span(first);
                let numeric = self.parse_numeric_literal(first, false, sp)?;
                Ok(Some(self.add_expression(ParsedExpr::Literal(numeric), sp)))
            }
            K::Ident => {
                let ident = self.make_ident(first);
                let Some(value) = self.bool_literal_from_string(ident) else { return Ok(None) };
                self.advance();
                let sp = self.tok_span(first);
                Ok(Some(self.add_expression(ParsedExpr::Literal(ParsedLiteral::Bool(value)), sp)))
            }
            _ => Ok(None),
        }
    }

    fn parse_fmt_spec(&mut self) -> ParseResult<Option<FmtSpec>> {
        let token = self.peek();
        match token.kind {
            K::FmtSpec => {
                self.advance();
                self.emit_semantic_token(token, SemanticTokenKind::Operator);
                Ok(FmtSpec::parse(&self.token_chars(token)[1..]))
            }
            K::Colon => Err(self.error(FmtSpec::INVALID_MESSAGE, token)),
            _ => Ok(None),
        }
    }

    fn expect_string(&mut self) -> ParseResult<ParsedExprId> {
        let first = self.tokens.peek();

        let tmp_mark = self.ast.tmp.mark();
        let mut pending: List<StringPiece<InterpolatedStringPart>, ParsedTmp> =
            self.ast.tmp.new_list(8);
        let mut first_segment = true;

        // First we collect the token sequence: string segments stay raw for now
        // (a block literal's indentation can only be judged across all of them),
        // while interpolations parse to parts immediately
        loop {
            let current_token = self.tokens.next();
            match current_token.kind {
                // ${expr} interpolation case
                K::OpenBrace => {
                    let expr_id = match self.peek_kind() {
                        K::CloseBrace | K::FmtSpec => None,
                        _ => Some(self.expect_expression()?),
                    };
                    let spec = self.parse_fmt_spec()?;
                    let close = self.expect_kind(K::CloseBrace)?;
                    let part = match expr_id {
                        Some(expr_id) => InterpolatedStringPart::Expr(expr_id, spec),
                        None => {
                            let span = self.extend_token_span(current_token, close);
                            InterpolatedStringPart::Hole { spec, span }
                        }
                    };
                    pending.push_grow(&mut self.ast.tmp, StringPiece::Hole(part));
                }
                // Bare $ident interpolation case
                K::Ident => {
                    let text = self.token_chars(current_token);
                    let string_id = self.ast.idents.intern_mut(text);
                    self.emit_semantic_token(current_token, SemanticTokenKind::Variable);
                    let sp = self.tok_span(current_token);
                    let expr_id = self.add_expression(
                        ParsedExpr::Variable(ParsedVariable { name: QIdent::naked(string_id, sp) }),
                        sp,
                    );
                    pending.push_grow(
                        &mut self.ast.tmp,
                        StringPiece::Hole(InterpolatedStringPart::Expr(expr_id, None)),
                    );
                }
                k if k.is_string() => {
                    let StringTokenInfo { delim: _, done } = k.as_string().unwrap();
                    let text = self.token_chars(current_token);
                    pending.push_grow(
                        &mut self.ast.tmp,
                        StringPiece::Literal {
                            token: current_token,
                            text,
                            starts_fresh: first_segment,
                        },
                    );
                    first_segment = false;
                    self.emit_semantic_token(current_token, SemanticTokenKind::String);

                    if done {
                        // Juxtaposed strings concatenate only on the same
                        // line; a string at the start of a line begins a new
                        // statement
                        let next = self.peek();
                        if next.kind.is_string() && !next.is_newline_preceded() {
                            first_segment = true;
                            continue;
                        } else {
                            break;
                        }
                    }
                }
                _k => {
                    return Err(
                        self.error("Unexpected token kind in string sequence", current_token)
                    );
                }
            }
        }

        let mut buf = std::mem::take(&mut self.string_buffer);
        let mut ends: List<u32, ParsedTmp> = self.ast.tmp.new_list(pending.len() as u32);
        if let Err(message) = cook_string(&pending, &mut buf, &mut ends) {
            self.string_buffer = buf;
            return Err(self.error(message, first));
        }
        let mut parts: AstList<InterpolatedStringPart> =
            self.ast.mem.new_list(pending.len() as u32);
        let mut cooked_ends = ends.iter();
        let mut cooked_start = 0;
        for piece in pending.iter() {
            match piece {
                StringPiece::Hole(part) => parts.push(*part),
                StringPiece::Literal { token, .. } => {
                    let cooked_end = *cooked_ends.next().unwrap() as usize;
                    let string_id = self.ast.idents.intern_mut(&buf[cooked_start..cooked_end]);
                    cooked_start = cooked_end;
                    parts.push(InterpolatedStringPart::String {
                        string_id,
                        span: self.tok_span(*token),
                    });
                }
            }
        }

        let result = if parts.len() == 1 {
            let InterpolatedStringPart::String { string_id, .. } = parts.iter().next().unwrap()
            else {
                panic!()
            };
            let literal = ParsedLiteral::String(*string_id);
            let sp = self.tok_span(first);
            Ok(self.add_expression(ParsedExpr::Literal(literal), sp))
        } else {
            let span = self.extend_tok_to_here(first);
            let string_interp =
                ParsedInterpolatedString { parts: parts.to_slice_trim(&mut self.ast.mem) };
            Ok(self.add_expression(ParsedExpr::InterpolatedString(string_interp), span))
        };
        self.string_buffer = buf;
        self.ast.tmp.reset_to(tmp_mark);
        result
    }

    fn expect_struct_type_field(&mut self) -> ParseResult<StructTypeField> {
        let (name, name_span, type_expr) =
            self.expect_named_or_punned("field", SemanticTokenKind::Property)?;
        Ok(StructTypeField { name, name_span, type_expr })
    }

    fn expect_type_expression(&mut self) -> ParseResult<ParsedTypeExprId> {
        let res = self.parse_type_expression();
        self.expect("type expression", res)
    }

    fn parse_type_expression(&mut self) -> ParseResult<Option<ParsedTypeExprId>> {
        let Some(mut result) = self.parse_base_type_expression()? else {
            return Ok(None);
        };
        loop {
            let next_kind = self.peek_kind();
            let is_member = (next_kind == K::Dot || next_kind == K::Colon)
                && !self.peek().is_whitespace_preceded();
            if is_member {
                self.advance();
                let (ident_token, ident) = self.expect_ident()?;
                self.emit_semantic_token(ident_token, SemanticTokenKind::Type);
                let result_span = self.ast.get_type_expr_span(result);
                let span = self.extend_span_tok(result_span, ident_token);
                let kind = if next_kind == K::Dot {
                    TypeMemberAccessKind::Dot
                } else {
                    TypeMemberAccessKind::Colon
                };
                let new = ParsedTypeExpr::MemberAccess(ParsedMemberAccess {
                    base: result,
                    member_kind: kind,
                    member_name: ident,
                    span,
                });
                let new_id = self.ast.type_exprs.add(new);
                result = new_id;
            } else {
                break;
            }
        }
        Ok(Some(result))
    }

    fn parse_base_type_expression(&mut self) -> ParseResult<Option<ParsedTypeExprId>> {
        let first = self.peek();
        if first.kind == K::Ident || self.peek_is_absolute_path() {
            let ident = self.make_ident(first);
            let b = &self.ast.idents.b;
            if ident == b.union || ident == b.packed {
                let kind = if ident == b.union {
                    ParsedRecordKind::Union
                } else {
                    ParsedRecordKind::Packed
                };
                self.expect_record_type(first, kind)
            } else if let Some(value) = self.bool_literal_from_string(ident) {
                self.advance();
                let sp = self.tok_span(first);
                let literal = ParsedTypeExpr::StaticLiteral(ParsedLiteral::Bool(value), sp);
                Ok(Some(self.ast.type_exprs.add(literal)))
            } else if ident == b.either {
                let sum = self.expect_sum_type_expression()?;
                let type_expr_id = self.ast.type_exprs.add(ParsedTypeExpr::Sum(sum));
                self.emit_semantic_token(first, SemanticTokenKind::Keyword);
                Ok(Some(type_expr_id))
            } else if ident == b.type_of {
                self.advance();
                self.expect_kind(K::OpenParen)?;
                let target_expr = self.expect_expression()?;
                let end = self.expect_kind(K::CloseParen)?;
                let span = self.extend_token_span(first, end);
                let type_of = ParsedTypeExpr::TypeOf(ParsedTypeOf { target_expr, span });
                self.emit_semantic_token(first, SemanticTokenKind::Function);
                Ok(Some(self.ast.type_exprs.add(type_of)))
            } else if ident == b.static_ {
                self.advance();
                let inner_type_expr = self.expect_type_expression()?;
                let span = self.extend_tok_to_here(first);
                let static_expr = ParsedTypeExpr::Static(ParsedStaticFamilyTypeExpr {
                    family_type_expr: inner_type_expr,
                    span,
                });
                self.emit_semantic_token(first, SemanticTokenKind::Keyword);
                Ok(Some(self.ast.type_exprs.add(static_expr)))
            } else if ident == b.some {
                self.advance();
                let inner_expr = self.expect_type_expression()?;
                let span = self.extend_tok_to_here(first);
                let quantifier =
                    ParsedTypeExpr::SomeQuant(SomeQuantifier { inner_type_expr: inner_expr, span });
                self.emit_semantic_token(first, SemanticTokenKind::Keyword);
                Ok(Some(self.ast.type_exprs.add(quantifier)))
            } else {
                let base_name = self.qident_from(first, ident)?;
                self.emit_semantic_token_span(base_name.name_span, SemanticTokenKind::Type);
                let type_params = self.parse_bracketed_type_args()?;
                let span = if !base_name.has_path() && type_params.is_empty() {
                    base_name.name_span
                } else {
                    self.extend_tok_to_here(first)
                };
                Ok(Some(self.ast.type_exprs.add(ParsedTypeExpr::TypeApplication(
                    TypeApplication { name: base_name, args: type_params, span },
                ))))
            }
        } else if first.kind == K::OpenParen {
            self.advance();
            let expr = self.expect_type_expression()?;
            // Note: Here would be where we would support tuples (if we did paren tuples)
            self.expect_kind(K::CloseParen)?;
            Ok(Some(expr))
        } else if first.kind == K::Asterisk {
            self.advance();
            let type_expr = self.expect_type_expression()?;
            let span = self.extend_tok_to_here(first);
            Ok(Some(
                self.ast
                    .type_exprs
                    .add(ParsedTypeExpr::Reference(ParsedReference { base: type_expr, span })),
            ))
        } else if first.kind == K::OpenBrace {
            self.expect_record_type(first, ParsedRecordKind::Struct)
        } else if first.kind == K::QuestionMark {
            self.advance();
            let base = self.expect_type_expression()?;
            let span = self.extend_tok_to_here(first);
            let opt_id =
                self.ast.type_exprs.add(ParsedTypeExpr::Optional(ParsedOptional { base, span }));
            Ok(Some(opt_id))
        } else if first.kind == K::KeywordFn {
            let fun = self.expect_function_type()?;
            Ok(Some(fun))
        } else if first.kind == K::KeywordBuiltin {
            self.advance();
            let sp = self.tok_span(first);
            let builtin_id = self.ast.type_exprs.add(ParsedTypeExpr::Builtin(sp));
            self.emit_semantic_token(first, SemanticTokenKind::Keyword);
            Ok(Some(builtin_id))
        } else if first.kind == K::Hash {
            self.advance();
            self.emit_semantic_token(first, SemanticTokenKind::Operator);
            let (start, _) = self.expect_ident_chars("type")?;
            self.emit_semantic_token(start, SemanticTokenKind::Keyword);
            let static_expr_body = self.expect_expression()?;
            let span = self.extend_tok_to_here(first);
            let type_expr_id =
                self.ast.type_exprs.add(ParsedTypeExpr::ExecStatic(ExecStaticTypeExpr {
                    body_expr: static_expr_body,
                    span,
                }));
            Ok(Some(type_expr_id))
        } else if let Some(literal_expr_id) = self.parse_literal_atom()? {
            if let ParsedExpr::Literal(l) = self.ast.exprs.get(literal_expr_id) {
                let span = self.ast.exprs.get_span(literal_expr_id);
                let type_expr_id = self.ast.type_exprs.add(ParsedTypeExpr::StaticLiteral(*l, span));
                Ok(Some(type_expr_id))
            } else {
                Err(self.error("This literal can't be used as a type", first))
            }
        } else {
            Ok(None)
        }
    }

    fn expect_record_type(
        &mut self,
        first: Token,
        kind: ParsedRecordKind,
    ) -> ParseResult<Option<ParsedTypeExprId>> {
        self.advance();
        if kind != ParsedRecordKind::Struct {
            self.expect_kind(K::OpenBrace)?;
        }
        let mut fields = self.ast.mem.new_list(0);
        self.eat_delimited(
            "Struct fields",
            &mut fields,
            true,
            K::CloseBrace,
            Parser::expect_struct_type_field,
        )?;
        let span = self.extend_tok_to_here(first);
        let struc =
            StructType { fields: fields.to_slice_trim(&mut self.ast.mem), span, record_kind: kind };
        Ok(Some(self.ast.type_exprs.add(ParsedTypeExpr::Struct(struc))))
    }

    fn expect_function_type(&mut self) -> ParseResult<ParsedTypeExprId> {
        let start = self.expect_kind(K::KeywordFn)?;
        let mut params: AstList<ParsedTypeExprId> = self.ast.mem.new_list(0);
        let open_paren = self.maybe_consume(K::OpenParen).is_some();
        let loop_end_kind = if open_paren { K::CloseParen } else { K::RThinArrow };
        let no_params = open_paren && self.peek_kind() == K::CloseParen;
        if no_params {
            self.advance();
        } else {
            loop {
                let (one, two, three) = self.peek_three();
                let expr = if one.kind == K::Ident
                    && two.is_kind_nonspaced(K::Colon)
                    && three.is_whitespace_preceded()
                {
                    // Parse a name and a type expression
                    // For now, throw away the name
                    // It has value just as a label in the source code
                    self.advance_n(2);
                    self.expect_type_expression()?
                } else {
                    // unnamed; just parse a type expression
                    self.expect_type_expression()?
                };
                params.push_grow(&mut self.ast.mem, expr);
                if self.peek_kind() == loop_end_kind {
                    self.advance();
                    break;
                } else {
                    // If not terminated, expect a separator
                    self.expect_kind(K::Comma)?;
                }
            }
        }
        let return_type = if open_paren && self.maybe_consume(K::RThinArrow).is_none() {
            None
        } else {
            Some(self.expect_type_expression()?)
        };
        let span = self.extend_tok_to_here(start);
        let function_type = ParsedFunctionType {
            params: params.to_slice_trim(&mut self.ast.mem),
            return_type,
            span,
        };
        Ok(self.ast.type_exprs.add(ParsedTypeExpr::Function(function_type)))
    }

    fn expect_sum_type_expression(&mut self) -> ParseResult<ParsedSumType> {
        let (keyword, _) = self.expect_ident_chars("either")?;
        let (explicit_tag_type_expr, partial) =
            if self.maybe_consume_no_whitespace(K::OpenParen).is_some() {
                let tag_expr = self.expect_type_expression()?;
                let partial = if self.maybe_consume(K::Comma).is_some() {
                    let (partial_token, _) = self.expect_ident_chars("partial")?;
                    self.emit_semantic_token(partial_token, SemanticTokenKind::Keyword);
                    true
                } else {
                    false
                };
                self.expect_kind(K::CloseParen)?;
                (Some(tag_expr), partial)
            } else {
                (None, false)
            };
        self.expect_kind(K::OpenBrace)?;
        let mut variants = self.ast.mem.new_list(0);
        self.eat_delimited(
            "either members",
            &mut variants,
            true,
            K::CloseBrace,
            Parser::expect_sum_variant,
        )?;
        let span = self.extend_tok_to_here(keyword);
        Ok(ParsedSumType {
            variants: variants.to_slice_trim(&mut self.ast.mem),
            tag_type: explicit_tag_type_expr,
            partial,
            span,
        })
    }

    fn expect_sum_variant(&mut self) -> ParseResult<ParsedSumTypeVariant> {
        let (name, tag_name) = self.expect_ident()?;
        let payload_expression = if self.maybe_consume(K::OpenParen).is_some() {
            let payload_expr = self.expect_type_expression()?;
            let _close_paren = self.expect_kind(K::CloseParen)?;
            Some(payload_expr)
        } else {
            None
        };
        let explicit_value = if self.maybe_consume(K::Equals).is_none() {
            None
        } else if let Some((null_token, _)) = self.maybe_consume_ident_chars("null") {
            self.emit_semantic_token(null_token, SemanticTokenKind::Keyword);
            Some(ParsedVariantValue::Null)
        } else {
            let Some(num_result) = self.parse_literal_atom()? else {
                return Err(
                    self.error("Expected number after equals for member value", self.peek())
                );
            };
            let ParsedExpr::Literal(ParsedLiteral::Int(int_literal)) =
                self.ast.exprs.get(num_result)
            else {
                return Err(self
                    .error("Expected integer literal after equals for member value", self.peek()));
            };
            Some(ParsedVariantValue::Int(*int_literal))
        };
        Ok(ParsedSumTypeVariant {
            tag_name,
            payload: payload_expression,
            explicit_value,
            name_span: self.tok_span(name),
        })
    }

    fn expect_fn_arg(&mut self, is_explicit_context: bool) -> ParseResult<ParsedCallArg> {
        let name = if self.peek_kind() == K::Ident && self.peek_kind_n(1) == K::Equals {
            let name = self.make_ident(self.peek());
            self.advance_n(2);
            Some(name)
        } else {
            None
        };
        let expr = self.expect_expression()?;
        Ok(ParsedCallArg { name, value: expr, is_explicit_context })
    }

    fn expect_struct_field(&mut self) -> ParseResult<StructValueField> {
        let name = self.expect_kind(K::Ident)?;
        self.emit_semantic_token(name, SemanticTokenKind::Property);
        let span = self.tok_span(name);
        let name = self.make_ident(name);
        let value = if self.maybe_consume(K::Equals).is_none() {
            let variable = ParsedExpr::Variable(ParsedVariable { name: QIdent::naked(name, span) });
            StructValueFieldKind::Expr(self.add_expression(variable, span))
        } else if let Some(_t) = self.maybe_consume_ident_chars("uninit") {
            StructValueFieldKind::Uninit
        } else {
            StructValueFieldKind::Expr(self.expect_expression()?)
        };

        Ok(StructValueField { name, value, span })
    }

    /// `[type].{ <name> [= <expr>], ... }`; the type and dot are already consumed
    fn expect_struct_value(
        &mut self,
        first: Token,
        ty: Option<ParsedTypeExprId>,
    ) -> ParseResult<ParsedExprId> {
        self.expect_kind(K::OpenBrace)?;
        let mut fields = self.ast.mem.new_list(0);
        self.eat_delimited(
            "Struct",
            &mut fields,
            true,
            K::CloseBrace,
            Parser::expect_struct_field,
        )?;
        let span = self.extend_tok_to_here(first);
        let struct_value = ParsedStruct { ty, fields: fields.to_slice_trim(&mut self.ast.mem) };
        Ok(self.add_expression(ParsedExpr::Struct(struct_value), span))
    }

    fn parse_expression_with_postfix_ops(&mut self) -> ParseResult<Option<ParsedExprId>> {
        let Some(mut result) = self.parse_base_expression()? else { return Ok(None) };
        // Looping for postfix ops inspired by Jakt's parser
        let with_postfix: ParsedExprId = loop {
            let next_kind = self.peek_kind();
            let new_result = if next_kind == K::KeywordIs {
                if self.peek_kind_n(1) == K::OpenBrace {
                    // `is {` are match arms, which belong to the enclosing `if`
                    None
                } else {
                    self.advance();
                    let pattern = self.expect_parse_pattern()?;

                    let original_span = self.get_expression_span(result);
                    let span = self.extend_to_here(original_span);
                    let is_expression_id = self.add_expression(
                        ParsedExpr::Is(ParsedIsExpr { target_expression: result, pattern }),
                        span,
                    );
                    Some(is_expression_id)
                }
            } else if next_kind == K::OpenParen && !self.peek().is_whitespace_preceded() {
                // An expression call: <expr>(param1, param2)
                let call_args = self.expect_fn_call_args()?;
                let self_arg = result;
                let span = self.extend_to_here(self.get_expression_span(self_arg));
                let call = ParsedExprCall {
                    called_expr: result,
                    args: call_args.to_slice_trim(&mut self.ast.mem),
                };
                let call_expr_id = self.add_expression(ParsedExpr::CallOnExpr(call), span);
                Some(call_expr_id)
            } else if next_kind == K::Dot && self.peek_starts_postfix_dot() {
                self.advance();
                if self.peek_kind() == K::OpenBracket {
                    Some(self.expect_index_postfix(result)?)
                } else {
                    Some(self.expect_member_postfix(result)?)
                }
            } else if next_kind == K::Colon && self.tokens.peek_n(1).is_whitespace_preceded() {
                self.advance();
                let ty = self.expect_type_expression()?;
                let span = self.extend_to_here(self.get_expression_span(result));
                Some(self.add_expression(
                    ParsedExpr::TypeHint(ParsedTypeHint { inner: result, ty }),
                    span,
                ))
            } else {
                None
            };
            if let Some(new_result) = new_result {
                result = new_result;
            } else {
                break result;
            }
        };
        Ok(Some(with_postfix))
    }

    fn peek_starts_postfix_dot(&self) -> bool {
        let dot = self.peek();
        if !dot.is_whitespace_preceded() {
            return true;
        }
        dot.is_newline_preceded() && !self.is_zero_or_struct_literal(self.tokens.peek_n(1))
    }

    fn expect_member_postfix(&mut self, result: ParsedExprId) -> ParseResult<ParsedExprId> {
        let target = self.peek();
        match target.kind {
            K::Ident | K::Asterisk | K::Bang | K::Amp => self.advance(),
            _ => {
                return Err(self.error_expected("Field name, or postfix *, !, &, or [", target));
            }
        }
        let type_args = if self.peek().is_kind_nonspaced(K::OpenBracket) {
            self.parse_bracketed_type_args()?
        } else {
            MSlice::empty()
        };
        let has_parens = self.peek().is_kind_nonspaced(K::OpenParen);
        if has_parens || !type_args.is_empty() {
            let mut args =
                if has_parens { self.expect_fn_call_args()? } else { self.ast.mem.new_list(1) };
            let self_arg = result;
            let name = self.make_ident(target);

            let index_of_first_explicit_arg =
                args.iter().position(|a| !a.is_explicit_context).unwrap_or(args.len());
            args.insert_grow(
                &mut self.ast.mem,
                index_of_first_explicit_arg,
                ParsedCallArg { name: None, value: self_arg, is_explicit_context: false },
            );
            let args_handle = args.to_slice_trim(&mut self.ast.mem);

            self.emit_semantic_token(target, SemanticTokenKind::Function);
            let span = self.extend_to_here(self.get_expression_span(self_arg));
            let name_span = self.tok_span(target);
            let call = ParsedCall::make(
                &mut self.ast.mem,
                QIdent::naked(name, name_span),
                type_args,
                args_handle,
                true,
            );
            Ok(self.add_expression(ParsedExpr::Call(call), span))
        } else {
            if target.kind == K::Ident {
                self.emit_semantic_token(target, SemanticTokenKind::Property);
            }
            let target_ident = self.make_ident(target);
            let span = self.extend_to_here(self.get_expression_span(result));
            let field_name_span = self.tok_span(target);
            Ok(self.add_expression(
                ParsedExpr::FieldAccess(FieldAccess {
                    base: result,
                    field_name: target_ident,
                    field_name_span,
                }),
                span,
            ))
        }
    }

    fn expect_index_postfix(&mut self, base: ParsedExprId) -> ParseResult<ParsedExprId> {
        let elements = self.expect_bracketed_elements("index")?;
        let span = self.extend_to_here(self.get_expression_span(base));
        Ok(self.add_expression(ParsedExpr::Index(ParsedIndex { base, elements }), span))
    }

    fn expect_bracketed_elements(&mut self, name: &str) -> ParseResult<AstSlice<ParsedExprId>> {
        let mut elements = self.ast.mem.new_list(0);
        self.eat_delimited_expect_opener(
            name,
            &mut elements,
            K::OpenBracket,
            false,
            K::CloseBracket,
            Parser::expect_expression,
        )?;
        Ok(elements.to_slice_trim(&mut self.ast.mem))
    }

    pub fn expect_block(&mut self, kind: ParsedBlockKind) -> ParseResult<ParsedBlock> {
        if self.peek_kind() != K::OpenBrace && self.is_after_completion_marker() {
            let span = self.tok_span(self.peek_back());
            return Ok(ParsedBlock { stmts: MSlice::empty(), kind, span });
        }
        let res = self.parse_block(kind);
        self.expect("block", res)
    }

    pub fn expect_expression(&mut self) -> ParseResult<ParsedExprId> {
        let res = self.parse_expression();
        self.expect("expression", res)
    }

    pub fn parse_expression(&mut self) -> ParseResult<Option<ParsedExprId>> {
        let Some(lhs) = self.parse_expression_with_postfix_ops()? else {
            return Ok(None);
        };
        let expr = self.parse_binary_op_rhs(lhs, 0)?;
        Ok(Some(expr))
    }

    /// "Sometimes go right" parser for binary operators with precedence climbing.
    /// it that recurses when the next operator binds tighter,
    /// otherwise stays at the current level to build left-associative chains.
    fn parse_binary_op_rhs(
        &mut self,
        mut lhs: ParsedExprId,
        min_precedence: usize,
    ) -> ParseResult<ParsedExprId> {
        loop {
            let Some(op_kind) = BinaryOpKind::from_tokenkind(self.peek_kind()) else {
                break;
            };
            if self.peek_starts_spaced_operand() {
                break;
            }
            let op_token = self.peek();
            let op_precedence = op_kind.precedence();

            // If this operator's precedence is too low, return to caller
            if op_precedence < min_precedence {
                break;
            }

            self.advance();

            // Parse the right-hand side
            let res = self.parse_expression_with_postfix_ops();
            let mut rhs = self.expect("rhs of binary op", res)?;

            // Look ahead: if next operator binds tighter, recurse to handle it first
            loop {
                let Some(next_op_kind) = BinaryOpKind::from_tokenkind(self.peek_kind()) else {
                    break;
                };
                if self.peek_starts_spaced_operand() {
                    break;
                }
                let next_precedence = next_op_kind.precedence();

                // Decide whether to "go right" (recurse) or "go left" (stay here)
                let should_recurse = next_precedence > op_precedence
                    || (next_precedence == op_precedence && op_kind.assoc_dir() == AssocDir::Right);

                if should_recurse {
                    // Next operator binds tighter: recurse with higher min precedence
                    let min_prec = if op_kind.assoc_dir() == AssocDir::Right {
                        op_precedence
                    } else {
                        op_precedence + 1
                    };
                    rhs = self.parse_binary_op_rhs(rhs, min_prec)?;
                } else {
                    // Next operator binds less tight: stay at current level
                    break;
                }
            }

            // Build the binary operation node
            let span = self.extend_expr_span(lhs, rhs);
            let operator_span = self.tok_span(op_token);
            lhs = self.add_expression(
                ParsedExpr::BinaryOp(BinaryOp { op_kind, operator_span, lhs, rhs }),
                span,
            );
        }

        Ok(lhs)
    }

    fn extend_expr_span(&mut self, expr1: ParsedExprId, expr2: ParsedExprId) -> Span {
        self.extend_span(self.get_expression_span(expr1), self.get_expression_span(expr2))
    }

    fn parse_bracketed_type_args(&mut self) -> ParseResult<AstSlice<NamedTypeArg>> {
        if self.maybe_consume(K::OpenBracket).is_none() {
            return Ok(MSlice::empty());
        }

        let mut type_args: List<NamedTypeArg, _> = self.ast.mem.new_list(0);
        self.eat_delimited("Type Arguments", &mut type_args, false, K::CloseBracket, |p| {
            let one = p.peek();
            let name = if one.kind == K::Ident && p.peek_kind_n(1) == K::Equals {
                let name_ident = p.make_ident(one);
                p.advance_n(2);
                Some(name_ident)
            } else {
                None
            };
            let type_expr = p.expect_type_expression()?;
            let span = p.extend_tok_to_here(one);
            Ok(NamedTypeArg { name, type_expr, span })
        })?;
        Ok(type_args.to_slice_trim(&mut self.ast.mem))
    }

    /// Decides whether the token can begin a 'quiet' (paren-free) variant
    /// payload: `:some 42`, `:err "oops"`, `:point .{ x = 1 }`. Blocks (`{`)
    /// never start a payload, so a trailing variant can't eat a following
    /// block (`if x == :none { .. }`). Empty structs don't either, keeping
    /// `if x is :a .{} else ...` juxtapositions working; write `:a(.{})` for
    /// an explicit empty-struct payload
    fn peek_starts_quiet_payload(&self) -> bool {
        match self.peek_kind() {
            K::Ident => !matches!(self.token_chars(self.peek()), "return" | "break" | "continue"),
            K::Numeric | K::Char | K::OpenBracket => true,
            K::Dot => {
                let two = self.tokens.peek_n(1);
                (two.is_kind_nonspaced(K::OpenBrace) && self.peek_kind_n(2) != K::CloseBrace)
                    || self.is_zero_literal_nonspaced(two)
            }
            // A nested variant like `:ok :some`; a spaced ident is a type hint: `:foo: t`
            K::Colon => self.tokens.peek_n(1).is_kind_nonspaced(K::Ident),
            K::Minus => self.tokens.peek_n(1).is_kind_nonspaced(K::Numeric),
            k => k.is_string(),
        }
    }

    fn parse_variant_payload(&mut self) -> ParseResult<Option<ParsedExprId>> {
        // Payloads never cross a line break: a variant at end of line is bare
        if self.peek().is_newline_preceded() {
            return Ok(None);
        }
        if self.maybe_consume(K::OpenParen).is_some() {
            let payload = self.expect_expression()?;
            self.expect_kind(K::CloseParen)?;
            Ok(Some(payload))
        } else if self.peek_starts_quiet_payload() {
            Ok(Some(self.expect_expression_with_postfix_ops()?))
        } else {
            Ok(None)
        }
    }

    fn expect_namespaced_ident(&mut self) -> ParseResult<QIdent> {
        let first = self.peek();
        if first.kind != K::Ident && !self.peek_is_absolute_path() {
            return Err(self.error(format!("Expected {}", K::Ident), first));
        }
        let first_ident = self.make_ident(first);
        self.qident_from(first, first_ident)
    }

    fn qident_from(&mut self, first: Token, first_ident: StringId) -> ParseResult<QIdent> {
        let mut namespaces: AstList<IdentSpanned> = self.ast.mem.new_list(0);
        let first_span = self.tok_span(first);
        if first.kind == K::Slash {
            let marker = IdentSpanned::make(StringId::EMPTY, first_span);
            namespaces.push_grow(&mut self.ast.mem, marker);
            self.advance();
        } else if self.peek_kind_n(1) != K::Slash || self.tokens.peek_n(1).is_whitespace_preceded()
        {
            self.advance();
            return Ok(QIdent::naked(first_ident, first_span));
        } else {
            namespaces.push_grow(&mut self.ast.mem, IdentSpanned::make(first_ident, first_span));
            self.advance_n(2);
        }
        loop {
            let (a, b) = self.tokens.peek_two();
            if a.kind == K::Ident && b.kind == K::Slash && !b.is_whitespace_preceded() {
                self.advance_n(2);
                let ident = self.make_ident_spanned(a);
                namespaces.push_grow(&mut self.ast.mem, ident);
            } else {
                break;
            }
        }
        let path = namespaces.to_slice_trim(&mut self.ast.mem);
        let (name, name_ident) = self.expect_ident()?;
        let name_span = self.tok_span(name);
        Ok(QIdent::make(&mut self.ast.mem, path, name_ident, name_span))
    }

    #[inline]
    pub fn parse_compiler_debug(&mut self) -> bool {
        if self.peek_kind() != K::Hash || self.peek_kind_n(1) != K::Ident {
            return false;
        }
        let second = self.tokens.peek_n(1);
        let is_debug = !second.is_whitespace_preceded() && self.token_chars(second) == "debug";
        if is_debug {
            self.advance_n(2);
        }
        is_debug
    }

    /// `return`, `break`, and `continue` take an optional paren-free payload
    fn parse_loop_label(&mut self) -> ParseResult<Option<StringId>> {
        let (at, name) = self.peek_two();
        if at.kind != K::At {
            return Ok(None);
        }
        if !name.is_kind_nonspaced(K::Ident) {
            return Err(self.error("Expected a label name directly after @", name));
        }
        self.advance_n(2);
        self.emit_semantic_token(name, SemanticTokenKind::Variable);
        Ok(Some(self.make_ident(name)))
    }

    fn parse_control_flow_expr(
        &mut self,
        first: Token,
        ident: StringId,
    ) -> ParseResult<ParsedExprId> {
        let is_return = ident == self.ast.idents.b.return_;
        let is_break = ident == self.ast.idents.b.break_;
        self.advance();
        self.emit_semantic_token(first, SemanticTokenKind::Keyword);
        let label = if is_return { None } else { self.parse_loop_label()? };
        // The payload never crosses a line break: `return` at end of line is bare
        let payload =
            if self.peek().is_newline_preceded() { None } else { self.parse_expression()? };
        let span = self.extend_tok_to_here(first);
        let expr = if is_return {
            ParsedExpr::Return(ParsedReturn { value: payload })
        } else if is_break {
            ParsedExpr::Break(ParsedBreak { label, value: payload })
        } else {
            if payload.is_some() {
                return Err(self.error("continue takes no value", first));
            }
            ParsedExpr::Continue(ParsedContinue { label })
        };
        Ok(self.add_expression(expr, span))
    }

    /// "Base" in "base expression" simply means ignoring postfix and
    /// binary operations, in terms of recursion or induction, its an atom,
    /// or a 'base case'; it doesn't have any real meaning at the language level
    fn parse_base_expression(&mut self) -> ParseResult<Option<ParsedExprId>> {
        let first = self.peek();
        match first.kind {
            K::OpenParen => {
                self.advance();
                let expr = self.expect_expression()?;
                let close_paren = self.expect_kind(K::CloseParen)?;
                let span = self.extend_token_span(first, close_paren);
                self.ast.exprs.set_span(expr, span);
                Ok(Some(expr))
            }
            K::KeywordFn => Ok(Some(self.expect_lambda()?)),
            K::KeywordWhile => Ok(Some(self.expect_while_loop()?)),
            K::KeywordLoop => {
                self.advance();
                let label = self.parse_loop_label()?;
                let body = self.expect_block(ParsedBlockKind::LoopBody)?;
                let span = self.extend_tok_span(first, body.span);
                Ok(Some(
                    self.add_expression(ParsedExpr::Loop(ParsedLoopExpr { label, body }), span),
                ))
            }
            K::KeywordFor => {
                let for_expr = self.expect_for_expr(false)?;
                Ok(Some(for_expr))
            }
            K::KeywordNot => {
                self.advance();
                let expr = self.expect_expression_with_postfix_ops()?;
                let next = self.peek();
                if let Some(op) = BinaryOpKind::from_tokenkind(next.kind) {
                    if !self.peek_starts_spaced_operand() {
                        return Err(self.error(
                            format!(
                                "`not` followed by `{op}` is ambiguous; use parens to disambiguate"
                            ),
                            next,
                        ));
                    }
                }
                let span = self.extend_tok_span(first, self.get_expression_span(expr));
                Ok(Some(self.add_expression(ParsedExpr::Not(ParsedNot { expr }), span)))
            }
            K::Colon => {
                self.advance();
                Ok(Some(self.parse_variant(first, first, None)?))
            }
            K::KeywordBuiltin => {
                self.advance();
                let sp = self.tok_span(first);
                Ok(Some(self.add_expression(ParsedExpr::Builtin, sp)))
            }
            K::OpenBrace => {
                let block = self.expect_block(ParsedBlockKind::LexicalBlock)?;
                Ok(Some(self.add_expression(ParsedExpr::Block(block), block.span)))
            }
            K::Dot => {
                self.advance();
                let next = self.peek();
                if self.is_zero_literal_nonspaced(next) {
                    self.advance();
                    let span = self.extend_token_span(first, next);
                    Ok(Some(self.add_zero_literal(span)))
                } else {
                    Ok(Some(self.expect_struct_value(first, None)?))
                }
            }
            K::KeywordIf => {
                self.advance();
                Ok(Some(self.expect_if_expr(first, false)?))
            }
            K::OpenBracket => Ok(Some(self.expect_list_literal(first, None)?)),
            K::Dollar => {
                self.advance();
                Ok(Some(self.expect_macro_call(first)?))
            }
            K::BackSlash => {
                self.advance();
                let content = if self.peek_kind() == K::OpenBrace {
                    self.expect_raw_token_group()?
                } else {
                    let parsed_stmt = self.expect_statement()?;
                    self.ast.get_stmt_span(parsed_stmt)
                };
                let span = self.extend_tok_to_here(first);
                Ok(Some(self.add_expression(ParsedExpr::Code(ParsedCode { content }), span)))
            }
            K::Hash => {
                if self.parse_compiler_debug() {
                    let Some(expr) = self.parse_base_expression()? else {
                        return Err(self.error_expected("expression following #debug", self.peek()));
                    };
                    self.ast.exprs.set_debug(expr);
                    return Ok(Some(expr));
                }
                self.advance();

                let maybe_directive = self.peek();
                if let Some(static_expr) = self.parse_static_expr(first, maybe_directive, None)? {
                    Ok(Some(static_expr))
                } else {
                    match maybe_directive.kind {
                        K::KeywordFor => {
                            let for_expr = self.expect_for_expr(true)?;
                            Ok(Some(for_expr))
                        }
                        K::KeywordIf => {
                            self.advance();
                            Ok(Some(self.expect_if_expr(maybe_directive, true)?))
                        }
                        _ => Err(self.error_here("Unknown directive following #")),
                    }
                }
            }
            _ => {
                if first.kind == K::Ident || self.peek_is_absolute_path() {
                    let ident = self.make_ident(first);
                    let b = &self.ast.idents.b;
                    let is_control_flow =
                        ident == b.return_ || ident == b.break_ || ident == b.continue_;
                    let bool_literal = self.bool_literal_from_string(ident);
                    if is_control_flow {
                        return self.parse_control_flow_expr(first, ident).map(Some);
                    }
                    if let Some(value) = bool_literal {
                        self.advance();
                        let sp = self.tok_span(first);
                        let literal = ParsedExpr::Literal(ParsedLiteral::Bool(value));
                        return Ok(Some(self.add_expression(literal, sp)));
                    }
                    let namespaced_ident = self.qident_from(first, ident)?;
                    if self.peek_starts_nominated_literal(false) {
                        return self
                            .parse_nominated_literal(first, namespaced_ident, MSlice::empty())
                            .map(Some);
                    }
                    let second = self.peek();
                    let second_kind = second.kind;
                    let is_call = match second_kind {
                        K::At => true,
                        K::OpenBracket | K::OpenParen => !second.is_whitespace_preceded(),
                        _ => false,
                    };
                    if is_call {
                        let first_type_args = if second_kind == K::OpenBracket {
                            self.parse_bracketed_type_args()?
                        } else {
                            MSlice::empty()
                        };
                        if self.peek_starts_nominated_literal(true) {
                            return self
                                .parse_nominated_literal(first, namespaced_ident, first_type_args)
                                .map(Some);
                        }
                        let next = self.peek();
                        match next.kind {
                            K::OpenParen if !next.is_whitespace_preceded() => {
                                let args = self.expect_fn_call_args()?;
                                let span = self.extend_tok_to_here(first);
                                self.emit_semantic_token_span(
                                    namespaced_ident.name_span,
                                    SemanticTokenKind::Function,
                                );
                                let args = args.to_slice_trim(&mut self.ast.mem);
                                let call = ParsedCall::make(
                                    &mut self.ast.mem,
                                    namespaced_ident,
                                    first_type_args,
                                    args,
                                    false,
                                );
                                Ok(Some(self.add_expression(ParsedExpr::Call(call), span)))
                            }
                            K::At => {
                                // Qualified ability fn with first_type_args: Ability[<first_type_args>]@(int)/baz()
                                self.advance();
                                self.expect_kind(K::OpenParen)?;
                                let target_type = self.expect_type_expression()?;
                                self.expect_kind(K::CloseParen)?;
                                self.expect_kind(K::Slash)?;
                                let (fn_name_token, fn_name) = self.expect_ident()?;
                                let fn_name_span = self.tok_span(fn_name_token);
                                let fn_name = QIdent::naked(fn_name, fn_name_span);
                                let after_name = self.peek();
                                let fn_expr = if !after_name.is_whitespace_preceded()
                                    && matches!(after_name.kind, K::OpenParen | K::OpenBracket)
                                {
                                    let call_type_args = self.parse_bracketed_type_args()?;
                                    let args = self.expect_fn_call_args()?;
                                    let args = args.to_slice_trim(&mut self.ast.mem);
                                    ParsedExpr::Call(ParsedCall::make(
                                        &mut self.ast.mem,
                                        fn_name,
                                        call_type_args,
                                        args,
                                        false,
                                    ))
                                } else {
                                    ParsedExpr::Variable(ParsedVariable { name: fn_name })
                                };
                                let span = self.extend_tok_to_here(first);
                                let fn_expr_id = self.add_expression(fn_expr, span);

                                let ab_expr_span = self.extend_to_here(namespaced_ident.name_span);
                                let ability_expr_id = self.ast.mem.push_h(TypeApplication {
                                    name: namespaced_ident,
                                    args: first_type_args,
                                    span: ab_expr_span,
                                });
                                Ok(Some(self.add_expression(
                                    ParsedExpr::QualifiedAbilityFn(ParsedQAbilityFn {
                                        ability_expr: ability_expr_id,
                                        self_name: target_type,
                                        fn_expr: fn_expr_id,
                                    }),
                                    span,
                                )))
                            }
                            _ => {
                                if first_type_args.is_empty() {
                                    Err(self.error_here(
                                "Expected '(' for function call; or '@' for qualified ability impl",
                            ))
                                } else {
                                    let span = self.extend_tok_to_here(first);
                                    let call = ParsedCall::make(
                                        &mut self.ast.mem,
                                        namespaced_ident,
                                        first_type_args,
                                        MSlice::empty(),
                                        false,
                                    );
                                    let call_id = self.add_expression(ParsedExpr::Call(call), span);
                                    Ok(Some(call_id))
                                }
                            }
                        }
                    } else {
                        self.emit_semantic_token_span(
                            namespaced_ident.name_span,
                            SemanticTokenKind::Variable,
                        );
                        let span = if !namespaced_ident.has_path() {
                            namespaced_ident.name_span
                        } else {
                            self.extend_tok_to_here(first)
                        };
                        Ok(Some(self.add_expression(
                            ParsedExpr::Variable(ParsedVariable { name: namespaced_ident }),
                            span,
                        )))
                    }
                } else {
                    self.parse_literal_atom()
                }
            }
        }
    }

    fn expect_expression_with_postfix_ops(&mut self) -> ParseResult<ParsedExprId> {
        let res = self.parse_expression_with_postfix_ops();
        self.expect("expression", res)
    }

    /// `if <subject> is { <pat> [or <pat>]* [if <guard>] -> <expr>, ... }`
    /// The `if`, the subject and the `is` are already consumed.
    fn expect_match_arms(
        &mut self,
        subject: ParsedExprId,
        is_static: bool,
    ) -> ParseResult<ParsedExprId> {
        self.expect_kind(K::OpenBrace)?;
        let mut cases = self.ast.mem.new_list(8);
        while self.peek_kind() != K::CloseBrace {
            let tmp_mark = self.ast.tmp.mark();
            let mut arm_pattern_ids: List<ParsedPatternId, ParsedTmp> = self.ast.tmp.new_list(1);
            loop {
                let arm_pattern_id = self.expect_parse_pattern()?;
                arm_pattern_ids.push_grow(&mut self.ast.tmp, arm_pattern_id);
                if self.maybe_consume(K::KeywordOr).is_none() {
                    break;
                }
            }
            let patterns = MSS2::from_slice_in(arm_pattern_ids.as_slice(), &mut self.ast.mem);
            self.ast.tmp.reset_to(tmp_mark);

            let guard_condition_expr = if self.maybe_consume(K::KeywordIf).is_some() {
                Some(self.expect_expression()?)
            } else {
                None
            };

            self.expect_kind(K::RThinArrow)?;

            let arm_expr_id = self.expect_expression()?;
            let parsed_case =
                ParsedMatchCase { patterns, guard_condition_expr, expression: arm_expr_id };
            cases.push_grow(&mut self.ast.mem, parsed_case);

            let next = self.peek();
            if next.kind == K::Comma {
                self.advance();
            } else if next.kind != K::CloseBrace
                && !(next.is_newline_preceded() && self.is_after_completion_marker())
            {
                return Err(self.error_expected("comma or close brace", next));
            }
        }
        let close = self.expect_kind(K::CloseBrace)?;
        let subject_span = self.get_expression_span(subject);
        let span = self.extend_span_tok(subject_span, close);
        let cases_slice = cases.to_slice_trim(&mut self.ast.mem);
        let match_expr = ParsedMatch { match_subject: subject, cases: cases_slice, is_static };
        Ok(self.add_expression(ParsedExpr::Match(match_expr), span))
    }

    fn expect_for_expr(&mut self, is_static: bool) -> ParseResult<ParsedExprId> {
        // for (<binding> in) <iterable> {
        // ^   ^              ^
        // 1   2          ^3  2/4
        let first = self.expect_kind(K::KeywordFor)?;
        self.emit_semantic_token(first, SemanticTokenKind::Keyword);
        let label = self.parse_loop_label()?;
        let (second, third) = self.peek_two();
        let binding = if third.kind == K::KeywordIn {
            if second.kind != K::Ident {
                return Err(self.error("Expected identifiers between for and in keywords", second));
            }
            let binding_ident = self.make_ident(second);
            self.advance_n(2);
            self.emit_semantic_token_mods(
                second,
                SemanticTokenKind::Variable,
                SemanticToken::DECLARATION,
            );
            let binding_span = self.tok_span(second);
            let binding_expr = self.add_expression(
                ParsedExpr::Variable(ParsedVariable {
                    name: QIdent::naked(binding_ident, binding_span),
                }),
                binding_span,
            );
            Some(binding_expr)
        } else {
            None
        };
        let iterable_expr = self.expect_expression()?;
        let body_expr = self.expect_block(ParsedBlockKind::LoopBody)?;
        let span = self.extend_tok_span(first, body_expr.span);
        let inner = self.ast.mem.push_h(ForExpr {
            label,
            iterable_expr,
            binding,
            body_block: body_expr,
            is_static,
        });
        Ok(self.add_expression(ParsedExpr::For(ParsedFor { inner }), span))
    }

    fn expect_lambda_arg_defn(&mut self) -> ParseResult<LambdaArgDefn> {
        let (binding_token, binding) = self.expect_ident()?;
        self.emit_semantic_token_mods(
            binding_token,
            SemanticTokenKind::Variable,
            SemanticToken::DECLARATION,
        );
        let ty = if self.maybe_consume(K::Colon).is_some() {
            Some(self.expect_type_expression()?)
        } else {
            None
        };
        Ok(LambdaArgDefn { ty, binding, span: self.tok_span(binding_token) })
    }

    fn expect_lambda(&mut self) -> ParseResult<ParsedExprId> {
        let start = self.peek();
        match start.kind {
            K::KeywordFn => Ok(()),
            _ => Err(self.error_expected("lambda starting with fn", start)),
        }?;
        self.advance();

        let mut captures: AstList<LambdaCapture> = self.ast.mem.new_list(0);
        if let Some(open_bracket) = self.maybe_consume(K::OpenBracket) {
            loop {
                let next = self.peek();
                match next.kind {
                    K::CloseBracket => {
                        self.advance();
                        break;
                    }
                    K::Comma => {
                        self.advance();
                    }
                    K::Ident => {
                        let (name_token, name) = self.expect_ident()?;
                        let mut span = self.tok_span(name_token);
                        let mut by_ref = false;
                        let (dot, amp) = self.peek_two();
                        if dot.is_kind_nonspaced(K::Dot) && amp.kind == K::Amp {
                            self.advance();
                            let amp_token = self.tokens.next();
                            by_ref = true;
                            span = self.extend_span_tok(span, amp_token);
                        }
                        captures.push_grow(&mut self.ast.mem, LambdaCapture { name, by_ref, span });
                    }
                    _ => return Err(self.error_expected("capture name, `.&`, `,`, or `]`", next)),
                }
            }
            if captures.is_empty() {
                return Err(self.error(
                    "Empty capture list; use plain `fn` for a non-capturing function literal",
                    open_bracket,
                ));
            }
        }

        let maybe_open_paren = self.maybe_consume(K::OpenParen);
        let mut arguments: AstList<LambdaArgDefn> = self.ast.mem.new_list(0);
        let mut return_type: Option<ParsedTypeExprId> = None;
        loop {
            let next = self.peek();
            match next.kind {
                K::Dot => {
                    if maybe_open_paren.is_some() {
                        // Incompatible
                        return Err(self.error_expected("close paren or more stuff", next));
                    }
                    self.advance();
                    break;
                }
                K::RThinArrow => {
                    self.advance();
                    return_type = Some(self.expect_type_expression()?);
                    if maybe_open_paren.is_some() {
                        self.expect_kind(K::CloseParen)?;
                    } else {
                        self.expect_kind(K::Dot)?;
                    }
                    break;
                }
                K::CloseParen => {
                    if maybe_open_paren.is_some() {
                        self.advance();
                    } else {
                        return Err(self.error_expected("close paren", next));
                    }
                    break;
                }
                K::Comma => {}
                K::Ident => {
                    let arg = self.expect_lambda_arg_defn()?;
                    arguments.push_grow(&mut self.ast.mem, arg);
                    let next = self.peek();

                    // If we're not terminating now, expect a comma
                    if next.kind != K::CloseParen
                        && next.kind != K::RThinArrow
                        && next.kind != K::Dot
                    {
                        self.expect_kind(K::Comma)?;
                    }
                }
                _ => return Err(self.error("Expected a comma, thin arrow, or close paren", next)),
            }
        }

        let body = self.expect_expression()?;
        let span = self.extend_tok_span(start, self.get_expression_span(body));
        let lambda = ParsedLambda {
            captures: captures.to_slice_trim(&mut self.ast.mem),
            arguments: arguments.to_slice_trim(&mut self.ast.mem),
            return_type,
            body,
        };
        Ok(self.add_expression(ParsedExpr::Lambda(lambda), span))
    }

    fn expect_fn_call_args(&mut self) -> ParseResult<AstList<ParsedCallArg>> {
        let is_context = self.peek_kind_n(1) == K::KeywordContext;

        let mut args: List<ParsedCallArg, _> = self.ast.mem.new_list(0);
        if is_context {
            self.expect_kind(K::OpenParen)?;
            self.expect_kind(K::KeywordContext)?;
            self.eat_delimited(
                "Function context arguments",
                &mut args,
                true,
                K::CloseParen,
                |p| p.expect_fn_arg(true),
            )?;
        };
        self.expect_kind(K::OpenParen)?;
        self.eat_delimited("Function arguments", &mut args, true, K::CloseParen, |p| {
            p.expect_fn_arg(false)
        })?;
        Ok(args)
    }

    fn expect_let(&mut self) -> ParseResult<ParsedLet> {
        let eaten_keyword = self.expect_kind(K::KeywordLet)?;
        self.emit_semantic_token(eaten_keyword, SemanticTokenKind::Keyword);
        let mut flags = 0u8;
        let mut context_abilities: List<TypeApplication, _> = self.ast.mem.new_list(0);
        self.eat_modifiers("let", LET_MODIFIERS, |p, modifier, _| {
            match modifier {
                "context" => {
                    flags |= ParsedLet::FLAG_CONTEXT;
                    // `let(context(impl <ability>, ..)) x = ...`: an ability-keyed context variable
                    if p.maybe_consume(K::OpenParen).is_some() {
                        p.expect_kind(K::KeywordImpl)?;
                        p.eat_delimited(
                            "Context abilities",
                            &mut context_abilities,
                            false,
                            K::CloseParen,
                            |p| p.expect_ability_expr(),
                        )?;
                    }
                }
                "returned" => flags |= ParsedLet::FLAG_RETURNED,
                _ => unreachable!(),
            }
            Ok(())
        })?;
        let name_token = self.expect_kind(K::Ident)?;
        self.emit_semantic_token_mods(
            name_token,
            SemanticTokenKind::Variable,
            SemanticToken::DECLARATION,
        );
        let typ = match self.maybe_consume(K::Colon) {
            None => Ok(None),
            Some(_) => self.parse_type_expression(),
        }?;
        let initializer_expression =
            if self.peek_kind() != K::Equals && self.is_after_completion_marker() {
                None
            } else {
                let equals = self.expect_kind(K::Equals)?;
                self.emit_semantic_token(equals, SemanticTokenKind::Operator);
                if self.maybe_consume_ident_chars("uninit").is_some() {
                    None
                } else {
                    Some(self.expect_expression()?)
                }
            };
        Ok(ParsedLet {
            name: self.make_ident(name_token),
            type_expr: typ,
            value: initializer_expression,
            context_abilities: context_abilities.to_slice_trim(&mut self.ast.mem),
            flags,
            span: self.tok_span(name_token),
        })
    }

    fn expect_require(&mut self) -> ParseResult<ParsedRequire> {
        let keyword_require_token = self.expect_kind(K::KeywordRequire)?;

        let condition_expr = self.expect_expression()?;

        let else_body = if let Some(_else) = self.maybe_consume(K::KeywordElse) {
            Some(self.expect_expression()?)
        } else {
            None
        };

        let span = self.extend_tok_to_here(keyword_require_token);
        Ok(ParsedRequire { condition_expr, else_body, span })
    }

    fn expect_global(
        &mut self,
        compile_condition: Option<ParsedExprId>,
    ) -> ParseResult<ParsedGlobalId> {
        let keyword_let_token = self.expect_kind(K::KeywordLet)?;
        let mut is_thread_local = false;
        let mut is_mutable = false;
        let mut linkage = Linkage::Standard;
        self.eat_modifiers("global", GLOBAL_MODIFIERS, |p, modifier, token| {
            match modifier {
                "tls" => is_thread_local = true,
                "mutable" => is_mutable = true,
                "extern" | "export" => {
                    if linkage != Linkage::Standard {
                        return Err(p.error_expected("a single extern or export modifier", token));
                    }
                    let link_name = if p.maybe_consume(K::OpenParen).is_some() {
                        let symbol = p.expect_dq_ident()?;
                        p.expect_kind(K::CloseParen)?;
                        Some(symbol)
                    } else {
                        None
                    };
                    linkage = if modifier == "extern" {
                        Linkage::External { module_id: p.module_id, provider: None, link_name }
                    } else {
                        Linkage::Exported { link_name }
                    };
                }
                _ => unreachable!(),
            }
            Ok(())
        })?;
        let name_token = self.expect_kind(K::Ident)?;
        let mut mods = SemanticToken::STATIC;
        mods |= if linkage.is_external() {
            SemanticToken::DECLARATION
        } else {
            SemanticToken::DEFINITION
        };
        if !is_mutable {
            mods |= SemanticToken::READONLY;
        }
        self.emit_semantic_token_mods(name_token, SemanticTokenKind::Variable, mods);
        let _colon = self.expect_kind(K::Colon)?;
        let type_expr = self.expect_type_expression()?;
        let value_expr = if linkage.is_external() {
            None
        } else {
            self.expect_kind(K::Equals)?;
            Some(self.expect_expression()?)
        };
        let span = self.extend_tok_to_here(keyword_let_token);
        let name = self.make_ident(name_token);
        let name_span = self.tok_span(name_token);
        let global_id = self.ast.add_global(ParsedGlobal {
            name,
            type_expr,
            value_expr,
            name_span,
            span,
            id: ParsedGlobalId::PENDING,
            linkage,
            is_thread_local,
            is_mutable,
            compile_condition,

            typer_state: typer::DeclareOutcome::Parsed,
        });
        Ok(global_id)
    }

    fn expect_assignment(
        &mut self,
        lhs: ParsedExprId,
        lhs_tokens_start: usize,
    ) -> ParseResult<AssignStmt> {
        if self.ast.collect_semantic_tokens {
            let tmp_mark = self.ast.tmp.mark();
            let mut place_spans: List<Span, ParsedTmp> = self.ast.tmp.new_list(4);
            let mut place = lhs;
            loop {
                match self.ast.exprs.get(place) {
                    ParsedExpr::Variable(v) => {
                        place_spans.push_grow(&mut self.ast.tmp, v.name.name_span);
                        break;
                    }
                    ParsedExpr::FieldAccess(f) => {
                        place_spans.push_grow(&mut self.ast.tmp, f.field_name_span);
                        place = f.base;
                    }
                    ParsedExpr::Index(i) => place = i.base,
                    _ => break,
                }
            }
            let tokens = self.ast.sources.get(self.file_id).semantic_tokens.to_mslice();
            for token in &mut self.ast.mem.getn_mut(tokens)[lhs_tokens_start..] {
                if place_spans.contains(&token.span) {
                    token.mods |= SemanticToken::MODIFICATION;
                }
            }
            self.ast.tmp.reset_to(tmp_mark);
        }
        self.expect_kind(K::Equals)?;
        let rhs = self.expect_expression()?;
        let span = self.extend_expr_span(lhs, rhs);
        Ok(AssignStmt { lhs, rhs, span })
    }

    fn expect_fn_param(&mut self, is_context: bool) -> ParseResult<ParsedFnParam> {
        let start = self.peek();
        let (name, _name_span, type_expr) =
            self.expect_named_or_punned("parameter", SemanticTokenKind::Variable)?;
        let span = self.extend_tok_to_here(start);
        let modifiers = FnArgDefModifiers::new(is_context);
        Ok(ParsedFnParam { name, type_expr, span, modifiers })
    }

    fn expect_named_or_punned(
        &mut self,
        what: &str,
        kind: SemanticTokenKind,
    ) -> ParseResult<(StringId, Span, ParsedTypeExprId)> {
        let (first, second) = self.peek_two();
        if first.kind == K::Ident && second.kind == K::Colon {
            let (name_token, name) = self.expect_ident()?;
            self.emit_semantic_token_mods(name_token, kind, SemanticToken::DECLARATION);
            self.advance();
            let name_span = self.tok_span(name_token);
            let type_expr = self.expect_type_expression()?;
            return Ok((name, name_span, type_expr));
        }
        let type_expr = self.expect_type_expression()?;
        match self.find_type_punned_name(type_expr) {
            Some(named) => Ok((named.0, named.1, type_expr)),
            None => Err(self.error(
                format!("This type does not supply a {what} name; write `name: type`"),
                first,
            )),
        }
    }

    fn find_type_punned_name(&self, type_expr: ParsedTypeExprId) -> Option<(StringId, Span)> {
        match self.ast.type_exprs.get(type_expr) {
            ParsedTypeExpr::Reference(r) => self.find_type_punned_name(r.base),
            ParsedTypeExpr::Optional(o) => self.find_type_punned_name(o.base),
            ParsedTypeExpr::TypeApplication(app) => Some((app.name.name, app.name.name_span)),
            _ => None,
        }
    }

    fn eat_fn_params(&mut self) -> ParseResult<(AstSlice<ParsedFnParam>, Span)> {
        let first = self.peek();
        let is_context = self.peek_kind_n(1) == K::KeywordContext;
        let mut params: List<ParsedFnParam, _> = self.ast.mem.new_list(0);
        if is_context {
            self.expect_kind(K::OpenParen)?;
            self.expect_kind(K::KeywordContext)?;
            self.eat_delimited(
                "Function context parameters",
                &mut params,
                true,
                K::CloseParen,
                |p| Parser::expect_fn_param(p, true),
            )?;
        };
        let fn_params_span = self.eat_delimited_expect_opener(
            "Function parameters",
            &mut params,
            K::OpenParen,
            true,
            K::CloseParen,
            |p| Parser::expect_fn_param(p, false),
        )?;
        let span = self.extend_tok_span(first, fn_params_span);
        Ok((params.to_slice_trim(&mut self.ast.mem), span))
    }

    fn eat_delimited_if_opener<T: Copy + 'static, F>(
        &mut self,
        name: &str,
        destination: &mut List<T, ParsedProgram>,
        opener: TokenKind,
        newline_delim: bool,
        terminator: TokenKind,
        parse: F,
    ) -> ParseResult<Option<Span>>
    where
        F: Fn(&mut Parser<'toks, 'module>) -> ParseResult<T>,
    {
        let next = self.peek();
        if next.kind == opener {
            self.advance();
            self.eat_delimited(name, destination, newline_delim, terminator, parse)?;
            let span = self.extend_tok_to_here(next);
            Ok(Some(span))
        } else {
            Ok(None)
        }
    }

    fn eat_delimited_expect_opener<T: Copy + 'static, F>(
        &mut self,
        name: &str,
        destination: &mut List<T, ParsedProgram>,
        opener: TokenKind,
        newline_delim: bool,
        terminator: TokenKind,
        parse: F,
    ) -> ParseResult<Span>
    where
        F: Fn(&mut Parser<'toks, 'module>) -> ParseResult<T>,
    {
        match self.eat_delimited_if_opener(
            name,
            destination,
            opener,
            newline_delim,
            terminator,
            parse,
        ) {
            Ok(None) => Err(self.error_here(opener)),
            Ok(Some(res)) => Ok(res),
            Err(err) => Err(err),
        }
    }

    fn eat_delimited<T: Copy + 'static, F>(
        &mut self,
        name: &str,
        destination: &mut List<T, ParsedProgram>,
        newline_delim: bool,
        terminator: TokenKind,
        parse: F,
    ) -> ParseResult<()>
    where
        F: Fn(&mut Parser<'toks, 'module>) -> ParseResult<T>,
    {
        loop {
            if self.peek_kind() == terminator {
                self.advance();
                return Ok(());
            }

            match parse(self) {
                Err(e) => {
                    self.ast.errors.push(e);
                    match self.scan_to_kind(&[K::Comma, terminator])? {
                        t if t.kind == K::Comma => continue,
                        t if t.kind == terminator => break Ok(()),
                        _ => {
                            break Err(
                                self.error_here(format!("Missing terminator {}", terminator))
                            );
                        }
                    }
                }
                Ok(elem) => {
                    destination.push_grow(&mut self.ast.mem, elem);
                }
            }

            let next_kind = self.peek_kind();
            if next_kind == terminator {
                self.advance();
                return Ok(());
            }
            if next_kind == K::Comma {
                self.advance();
                continue;
            }
            let next = self.peek();
            if newline_delim && next.is_newline_preceded() {
                continue;
            }
            let e = self.error_expected(format!("new line or ',' in between each {name}"), next);
            self.ast.errors.push(e);
            match self.scan_to_kind(&[K::Comma, terminator])? {
                t if t.kind == K::Comma => continue,
                t if t.kind == terminator => break Ok(()),
                _ => {
                    break Err(self.error_here(format!("Expected {} after all {name}", terminator)));
                }
            }
        }
    }

    fn scan_to_kind(&mut self, kinds: &[TokenKind]) -> ParseResult<Token> {
        loop {
            let n = self.tokens.next();
            if n.kind == K::Eof {
                let mut kinds_str = String::new();
                for (idx, k) in kinds.iter().enumerate() {
                    if idx > 0 {
                        kinds_str.push_str(", ");
                    }
                    write!(kinds_str, "{k}").unwrap();
                }
                return Err(self.error_here(format!("Reached EOF without finding {kinds_str}")));
            } else if kinds.contains(&n.kind) {
                return Ok(n);
            }
        }
    }

    /// `if <cond> <cons> [else <alt>]`, or the match `if <subject> is { <arms> }`.
    /// `#if` is the static form of both: only the chosen branch is typechecked
    fn expect_if_expr(&mut self, if_keyword: Token, is_static: bool) -> ParseResult<ParsedExprId> {
        let condition_expr = self.expect_expression()?;
        if self.peek_kind() == K::KeywordIs && self.peek_kind_n(1) == K::OpenBrace {
            self.advance();
            let match_id = self.expect_match_arms(condition_expr, is_static)?;
            let span = self.extend_tok_to_here(if_keyword);
            self.ast.exprs.set_span(match_id, span);
            return Ok(match_id);
        }
        let next = self.peek();
        let is_body_untyped = next.is_newline_preceded()
            || matches!(next.kind, K::CloseParen | K::CloseBracket | K::CloseBrace);
        let consequent_expr = if is_body_untyped && self.is_after_completion_marker() {
            let block = self.expect_block(ParsedBlockKind::LexicalBlock)?;
            self.add_expression(ParsedExpr::Block(block), block.span)
        } else {
            self.expect_expression()?
        };

        let alt = if let Some(_else_peek) = self.maybe_consume(K::KeywordElse) {
            let alt_result = self.expect_expression()?;
            Some(alt_result)
        } else {
            None
        };
        let end_span = alt
            .as_ref()
            .map(|a| self.get_expression_span(*a))
            .unwrap_or(self.get_expression_span(consequent_expr));
        let span = self.extend_tok_span(if_keyword, end_span);
        let if_expr = ParsedIfExpr { cond: condition_expr, cons: consequent_expr, alt, is_static };
        Ok(self.add_expression(ParsedExpr::If(if_expr), span))
    }

    fn expect_while_loop(&mut self) -> ParseResult<ParsedExprId> {
        let while_token = self.expect_kind(K::KeywordWhile)?;
        let label = self.parse_loop_label()?;
        let cond = self.expect_expression()?;
        let body = self.expect_block(ParsedBlockKind::LoopBody)?;
        let span = self.extend_tok_to_here(while_token);
        Ok(self.add_expression(ParsedExpr::While(ParsedWhileExpr { label, cond, body }), span))
    }

    fn expect_macro_call(&mut self, dollar: Token) -> ParseResult<ParsedExprId> {
        let name_token = self.peek();
        let is_name = name_token.kind == K::Ident || self.peek_is_absolute_path();
        if name_token.is_whitespace_preceded() || !is_name {
            return Err(self.error_expected("a macro name immediately following '$'", name_token));
        }
        self.emit_semantic_token(dollar, SemanticTokenKind::Operator);
        let name = self.expect_namespaced_ident()?;
        self.emit_semantic_token_span(name.name_span, SemanticTokenKind::Function);
        let type_args = if self.peek().is_whitespace_preceded() {
            MSlice::empty()
        } else {
            self.parse_bracketed_type_args()?
        };
        let has_parens = self.peek_kind() == K::OpenParen && !self.peek().is_whitespace_preceded();
        let mut args: List<ParsedCallArg, _> =
            if has_parens { self.expect_fn_call_args()? } else { self.ast.mem.new_list(0) };
        let group = self.peek();
        if group.kind == K::OpenBrace && !group.is_newline_preceded() {
            let content = self.expect_raw_token_group()?;
            let code = self.add_expression(ParsedExpr::Code(ParsedCode { content }), content);
            args.push_grow(&mut self.ast.mem, ParsedCallArg::unnamed(code));
        } else if !has_parens {
            return Err(self.error_expected("'(' or '{' after the macro name", group));
        }
        let span = self.extend_tok_to_here(dollar);
        let args = args.to_slice_trim(&mut self.ast.mem);
        let call = ParsedCall::make(&mut self.ast.mem, name, type_args, args, false);
        Ok(self.add_expression(ParsedExpr::Call(call), span))
    }

    fn expect_raw_token_group(&mut self) -> ParseResult<Span> {
        let open = self.expect_kind(K::OpenBrace)?;
        let first = self.peek();
        let mut depth = 1u32;
        loop {
            let tok = self.peek();
            match tok.kind {
                K::OpenBrace => depth += 1,
                K::CloseBrace => depth -= 1,
                K::Eof => return Err(self.error("Unclosed '{' token group", open)),
                _ => {}
            }
            if depth == 0 {
                break;
            }
            self.advance();
        }
        let content = if first.kind == K::CloseBrace {
            let open_span = self.tok_span(open);
            Span { global_start: open_span.end(), len: 0 }
        } else {
            let last = self.peek_back();
            self.extend_token_span(first, last)
        };
        self.advance();
        Ok(content)
    }

    pub fn expect_statement(&mut self) -> ParseResult<ParsedStmtId> {
        let stmt = match self.peek_kind() {
            K::KeywordUse => ParsedStmt::Use(UseStmt { use_id: self.expect_use()? }),
            K::KeywordLet => ParsedStmt::Let(self.expect_let()?),
            K::KeywordRequire => ParsedStmt::Require(self.expect_require()?),
            K::KeywordDefer => ParsedStmt::Defer(self.expect_defer()?),
            _ => {
                let tokens_before = self.semantic_token_count();
                let expr = self.expect_expression()?;
                if self.peek_kind() == K::Equals {
                    ParsedStmt::Assign(self.expect_assignment(expr, tokens_before)?)
                } else {
                    ParsedStmt::LoneExpression(expr)
                }
            }
        };
        Ok(self.ast.stmts.add(stmt))
    }

    pub fn parse_block(&mut self, kind: ParsedBlockKind) -> ParseResult<Option<ParsedBlock>> {
        let Some(block_start) = self.maybe_consume(K::OpenBrace) else {
            return Ok(None);
        };

        let stmts = self.parse_block_statements(K::CloseBrace)?;

        let span = self.extend_tok_to_here(block_start);
        Ok(Some(ParsedBlock { stmts: stmts.to_slice_trim(&mut self.ast.mem), kind, span }))
    }

    pub fn parse_block_statements(
        &mut self,
        terminator: TokenKind,
    ) -> ParseResult<List<ParsedStmtId, ParsedProgram>> {
        let mut stmts = self.ast.mem.new_list(4);
        let mut t = self.peek_kind();
        loop {
            if t == terminator {
                self.advance();
                return Ok(stmts);
            }
            if t == K::Eof {
                let back = self.peek_back();
                return Err(self.error_expected(format!("a statement or {terminator}"), back));
            }
            let cursor_before = self.tokens.cursor_position();
            match self.expect_statement() {
                Ok(stmt) => {
                    stmts.push_grow(&mut self.ast.mem, stmt);
                    t = self.peek_kind();
                    if t == K::Semicolon {
                        self.advance();
                        t = self.peek_kind();
                        continue;
                    }
                    if t == terminator || t == K::Eof || self.peek().is_newline_preceded() {
                        continue;
                    }
                    let e = self
                        .error_expected("new line or ';' in between each statement", self.peek());
                    self.ast.errors.push(e);
                }
                Err(e) => self.ast.errors.push(e),
            }
            if self.tokens.cursor_position() == cursor_before {
                self.advance();
            }
            if !self.recover_to_statement(terminator) {
                let back = self.peek_back();
                return Err(self.error_expected(format!("a statement or {terminator}"), back));
            }
            t = self.peek_kind();
        }
    }

    fn recover_to_statement(&mut self, terminator: TokenKind) -> bool {
        let mut depth: u32 = 0;
        loop {
            match self.peek_kind() {
                K::Eof => return false,
                k if k == terminator && depth == 0 => return true,
                K::Semicolon if depth == 0 => {
                    self.advance();
                    return true;
                }
                _ if depth == 0 && self.peek().is_newline_preceded() => return true,
                K::OpenBrace | K::OpenParen | K::OpenBracket => {
                    depth += 1;
                    self.advance();
                }
                K::CloseBrace | K::CloseParen | K::CloseBracket => {
                    depth = depth.saturating_sub(1);
                    self.advance();
                }
                _ => self.advance(),
            }
        }
    }

    fn parse_type_constraints(
        &mut self,
    ) -> ParseResult<MSlice<ParsedTypeConstraintExpr, ParsedProgram>> {
        if self.maybe_consume(K::Colon).is_some() {
            let mut constraints = self.ast.mem.new_list(8);
            loop {
                let constraint = self.expect_type_constraint_expr()?;
                constraints.push_grow(&mut self.ast.mem, constraint);
                if self.peek_kind() != K::KeywordAnd {
                    break;
                } else {
                    self.advance()
                }
            }
            Ok(constraints.to_slice_trim(&mut self.ast.mem))
        } else {
            Ok(MSlice::empty())
        }
    }

    fn expect_type_param(&mut self) -> ParseResult<ParsedTypeParam> {
        // fn foo[T: Into[bool] and Into[Baz], U: Into[int]]
        //        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        //           ^^^^^^^^^^     ^^^^^^^^^^^^^^^^^^^^^^^
        //           constraints
        let name_token = self.expect_kind(K::Ident)?;
        let name = self.make_ident(name_token);
        let constraints = self.parse_type_constraints()?;
        let span = self.extend_tok_to_here(name_token);
        Ok(ParsedTypeParam { name, span, constraints })
    }

    pub fn expect_function(
        &mut self,
        condition: Option<ParsedExprId>,
        compiler_debug: bool,
    ) -> ParseResult<ParsedFunctionId> {
        let fn_keyword = self.expect_kind(K::KeywordFn)?;
        let mut linkage: Option<Linkage> = None;
        let mut builtin: Option<ParsedBuiltin> = None;
        let mut provider: Option<ExternProvider> = None;
        let mut provider_token: Option<Token> = None;
        let mut is_native = false;
        let mut inlining = Inlining::Auto;
        let mut is_cold = false;
        let mut test: Option<TestRuns> = None;
        self.eat_modifiers("fn", FN_MODIFIERS, |p, modifier, token| {
            match modifier {
                "builtin" | "extern" | "export" => {
                    if linkage.is_some() || builtin.is_some() {
                        return Err(p.error_expected(
                            "a single builtin, extern, or export modifier",
                            token,
                        ));
                    }
                    let symbol = if p.maybe_consume(K::OpenParen).is_some() {
                        let symbol = p.expect_dq_ident()?;
                        p.expect_kind(K::CloseParen)?;
                        Some(symbol)
                    } else {
                        None
                    };
                    match modifier {
                        "builtin" => {
                            builtin = Some(match symbol {
                                Some(llvm_name) => ParsedBuiltin::Llvm(llvm_name),
                                None => ParsedBuiltin::ByName,
                            })
                        }
                        "extern" => {
                            linkage = Some(Linkage::External {
                                module_id: p.module_id,
                                provider: None,
                                link_name: symbol,
                            })
                        }
                        _ => linkage = Some(Linkage::Exported { link_name: symbol }),
                    }
                }
                "lib" | "wasm-import" => {
                    p.eat_extern_provider(modifier, token, &mut provider)?;
                    provider_token = Some(token);
                }
                "native" => is_native = true,
                "inline" | "noinline" => {
                    let requested =
                        if modifier == "inline" { Inlining::Always } else { Inlining::Never };
                    if inlining != Inlining::Auto && inlining != requested {
                        return Err(p.error_expected("one of inline or noinline", token));
                    }
                    inlining = requested;
                }
                "cold" => is_cold = true,
                "test" | "test-static" | "test-runtime" => {
                    if test.is_some() {
                        return Err(p.error_expected("a single test modifier", token));
                    }
                    test = Some(match modifier {
                        "test" => TestRuns::Both,
                        "test-static" => TestRuns::Static,
                        _ => TestRuns::Runtime,
                    });
                }
                _ => unreachable!(),
            }
            Ok(())
        })?;
        let linkage = linkage.unwrap_or(Linkage::Standard).with_default_provider(provider);
        if let Some(token) = provider_token
            && !linkage.is_external()
        {
            return Err(self.error_expected("the extern modifier beside lib or wasm-import", token));
        }
        let (func_name, func_name_id) = self.expect_ident()?;
        self.emit_semantic_token(fn_keyword, SemanticTokenKind::Keyword);
        let mut type_params: List<ParsedTypeParam, _> = self.ast.mem.new_list(0);
        self.eat_delimited_if_opener(
            "Function type parameters",
            &mut type_params,
            K::OpenBracket,
            false,
            TokenKind::CloseBracket,
            |p| p.expect_type_param(),
        )?;
        let (params, params_span) = self.eat_fn_params()?;
        let ret_type = if let Some(_colon) = self.maybe_consume(K::Colon) {
            Some(self.expect_type_expression()?)
        } else {
            None
        };
        let mut additional_type_constraints = self.ast.mem.new_list(0);
        if self.maybe_consume(K::KeywordWhere).is_some() {
            loop {
                let (name_token, name) = self.expect_ident()?;
                self.expect_kind(K::Colon)?;
                loop {
                    let constraint_expr = self.expect_type_constraint_expr()?;
                    let span = self.extend_tok_to_here(name_token);
                    additional_type_constraints.push_grow(
                        &mut self.ast.mem,
                        ParsedTypeConstraint { name, constraint_expr, span },
                    );
                    if self.peek_kind() == K::KeywordAnd {
                        self.advance()
                    } else {
                        break;
                    }
                }
                if self.peek_kind() == K::Comma {
                    self.advance()
                } else {
                    break;
                }
            }
        };

        let signature_span = self.extend_tok_to_here(func_name);
        let block = self.parse_block(ParsedBlockKind::FunctionBody)?;
        let name_mods =
            if block.is_some() { SemanticToken::DEFINITION } else { SemanticToken::DECLARATION };
        self.emit_semantic_token_mods(func_name, SemanticTokenKind::Function, name_mods);
        let end_span = block.as_ref().map(|b| b.span).unwrap_or(params_span);
        let block = match block {
            None => None,
            Some(block) => Some(self.add_expression(ParsedExpr::Block(block), block.span)),
        };
        let span = self.extend_tok_span(fn_keyword, end_span);
        let type_params_handle = type_params.to_slice_trim(&mut self.ast.mem);
        let additional_where_constraints =
            additional_type_constraints.to_slice_trim(&mut self.ast.mem);
        let name_span = self.tok_span(func_name);
        let function_id = self.ast.add_function(ParsedFunction {
            name: func_name_id,
            type_params: type_params_handle,
            params,
            ret_type,
            body: block,
            signature_span,
            span,
            name_span,
            linkage,
            builtin,
            is_native,
            inlining,
            is_cold,
            test,
            compiler_debug,
            additional_where_constraints,
            compile_condition: condition,
            id: ParsedFunctionId::PENDING,

            typer_state: typer::DeclareOutcome::Parsed,
        });
        Ok(function_id)
    }

    /// `macro name(params) { body }`. `macro` is a contextual keyword
    fn expect_macro_defn(&mut self, condition: Option<ParsedExprId>) -> ParseResult<ParsedMacroId> {
        let (first, second) = self.peek_two();
        let is_macro_defn =
            first.kind == K::Ident && second.kind == K::Ident && self.token_chars(first) == "macro";
        if !is_macro_defn {
            return Err(self.error_expected("macro definition", first));
        }
        self.advance();
        self.emit_semantic_token(first, SemanticTokenKind::Keyword);
        let (func_name, func_name_id) = self.expect_ident()?;
        self.emit_semantic_token_mods(
            func_name,
            SemanticTokenKind::Function,
            SemanticToken::DEFINITION,
        );
        let mut type_params: List<ParsedTypeParam, _> = self.ast.mem.new_list(0);
        self.eat_delimited_if_opener(
            "macro type parameters",
            &mut type_params,
            TokenKind::OpenBracket,
            false,
            TokenKind::CloseBracket,
            |p| p.expect_type_param(),
        )?;
        let (params, _params_span) = self.eat_fn_params()?;
        for param in self.ast.mem.getn(params) {
            if param.modifiers.is_context() {
                return Err(self.error("Macros cannot take context parameters", self.peek()));
            }
        }
        if self.peek_kind() == K::Colon {
            return Err(self
                .error("A macro's return type is implicit; it always returns code", self.peek()));
        }
        let signature_span = self.extend_tok_to_here(func_name);
        let block = self.parse_block(ParsedBlockKind::FunctionBody)?;
        let Some(block) = block else {
            return Err(self.error("Macros must have a body", self.peek()));
        };
        let end_span = block.span;
        let block = self.add_expression(ParsedExpr::Block(block), end_span);
        let span = self.extend_tok_span(first, end_span);
        let type_params_handle = type_params.to_slice_trim(&mut self.ast.mem);
        let name_span = self.tok_span(func_name);
        let macro_id = self.ast.add_macro(ParsedMacro {
            name: func_name_id,
            params,
            type_params: type_params_handle,
            body: block,
            signature_span,
            span,
            name_span,
            compile_condition: condition,
            id: ParsedMacroId::PENDING,
            typer_state: typer::DeclareOutcome::Parsed,
        });
        Ok(macro_id)
    }

    fn expect_dq_ident(&mut self) -> ParseResult<StringId> {
        let external_name_token = self.expect_kind(K::StringDoneDq)?;
        let string_text = self.token_chars(external_name_token);
        let Some(string_text_trimmed) =
            string_text.strip_prefix("\"").and_then(|s| s.strip_suffix("\""))
        else {
            return Err(
                self.error("Internal Error: expected string prefix/suffix", external_name_token)
            );
        };
        let ident = self.ast.idents.intern_mut(string_text_trimmed);
        Ok(ident)
    }

    fn expect_type_constraint_expr(&mut self) -> ParseResult<ParsedTypeConstraintExpr> {
        let next = self.peek();
        if next.kind == K::Ident && self.token_chars(next) == "static" {
            let static_type_expr = self.expect_type_expression()?;
            Ok(ParsedTypeConstraintExpr::Static(static_type_expr))
        } else if next.kind == K::Ident && self.token_chars(next) == "pred" {
            self.advance();
            let predicate_qident = self.expect_namespaced_ident()?;
            Ok(ParsedTypeConstraintExpr::Predicate(predicate_qident))
        } else {
            Ok(ParsedTypeConstraintExpr::Ability(self.expect_ability_expr()?))
        }
    }

    fn expect_ident(&mut self) -> ParseResult<(Token, StringId)> {
        let token = self.expect_kind(K::Ident)?;
        Ok((token, self.make_ident(token)))
    }

    fn expect_ident_lower(&mut self) -> ParseResult<(Token, StringId)> {
        let (token, ident) = self.expect_ident()?;
        let c = self.token_chars(token).chars().next().unwrap();
        if c != '_' && !c.is_lowercase() {
            return Err(self.error("This name must not be capitalized", token));
        }
        Ok((token, ident))
    }

    fn maybe_consume_ident_chars(&mut self, chars: &str) -> Option<(Token, StringId)> {
        if self.peek_kind() != K::Ident {
            return None;
        }
        let next = self.peek();
        if self.token_chars(next) != chars {
            return None;
        }
        self.advance();
        Some((next, self.make_ident(next)))
    }

    fn expect_ident_chars(&mut self, chars: &str) -> ParseResult<(Token, StringId)> {
        match self.maybe_consume_ident_chars(chars) {
            None => Err(self.error(format!("Expected '{chars}'"), self.peek())),
            Some(p) => Ok(p),
        }
    }

    /// `{ ...defns }` where every definition must be a fn; others are
    /// reported and dropped. Consumes the closing brace.
    fn expect_fn_definitions_block(
        &mut self,
        container: &str,
    ) -> ParseResult<AstSlice<ParsedFunctionId>> {
        self.expect_kind(K::OpenBrace)?;
        let defs = self.parse_definitions(K::CloseBrace);
        let mut functions: AstList<ParsedFunctionId> = self.ast.mem.new_list(defs.len());
        for defn in defs.as_slice(&self.ast.mem) {
            match defn {
                ParsedId::Function(fn_id) => functions.push_grow(&mut self.ast.mem, *fn_id),
                other => {
                    let span = self.ast.get_span_for_id(*other);
                    self.ast.errors.push(ParseError::Parse {
                        message: format!("Only fn definitions can appear in {container}"),
                        kind: K::Ident,
                        span,
                    });
                }
            }
        }
        Ok(functions.to_slice_trim(&mut self.ast.mem))
    }

    fn expect_ability_defn(
        &mut self,
        compile_condition: Option<ParsedExprId>,
    ) -> ParseResult<ParsedAbilityId> {
        fn expect_ability_type_param(p: &mut Parser) -> ParseResult<ParsedAbilityParameter> {
            let start_tok = p.peek();
            let start = p.tok_span(start_tok);
            let is_impl_param = p.maybe_consume(K::KeywordImpl).is_some();
            let name_token = p.expect_kind(K::Ident)?;
            let name = p.make_ident(name_token);
            let constraints = p.parse_type_constraints()?;
            let span = p.extend_span_tok(start, name_token);
            Ok(ParsedAbilityParameter { name, is_impl_param, constraints, span })
        }
        let keyword_ability = self.expect_kind(K::KeywordAbility)?;
        let name_token = self.expect_kind(K::Ident)?;
        let name_identifier = self.make_ident(name_token);
        let name_span = self.tok_span(name_token);
        let mut ability_params = self.ast.mem.new_list(0);
        if let Some(_params_open) = self.maybe_consume(K::OpenBracket) {
            self.eat_delimited(
                "Ability Parameter",
                &mut ability_params,
                false,
                K::CloseBracket,
                expect_ability_type_param,
            )?;
        };
        let functions = self.expect_fn_definitions_block("an ability definition")?;
        let span = self.extend_tok_to_here(keyword_ability);
        let params = ability_params.to_slice_trim(&mut self.ast.mem);
        let ability_id = self.ast.add_ability(ParsedAbility {
            name: name_identifier,
            functions,
            params,
            name_span,
            span,
            id: ParsedAbilityId::PENDING,
            compile_condition,
            typer_state: typer::DeclareOutcome::Parsed,
        });
        Ok(ability_id)
    }

    fn expect_ability_expr(&mut self) -> ParseResult<TypeApplication> {
        let name = self.expect_namespaced_ident()?;
        let args = self.parse_bracketed_type_args()?;
        let span = self.extend_to_here(name.name_span);
        Ok(TypeApplication { name, args, span })
    }

    fn expect_ability_impl(
        &mut self,
        compile_condition: Option<ParsedExprId>,
    ) -> ParseResult<ParsedAbilityImplId> {
        let keyword_impl = self.expect_kind(K::KeywordImpl)?;
        let mut generic_impl_params = self.ast.mem.new_list(0);
        if let Some(_open_bracket) = self.maybe_consume(K::OpenBracket) {
            self.eat_delimited(
                "Generic implementation parameters",
                &mut generic_impl_params,
                false,
                K::CloseBracket,
                |p| p.expect_type_param(),
            )?;
        }

        let ability_expr = self.expect_ability_expr()?;
        self.expect_kind(K::KeywordFor)?;
        let target_type = self.expect_type_expression()?;

        let functions = self.expect_fn_definitions_block("an ability impl")?;
        let span = self.extend_tok_to_here(keyword_impl);

        let generic_impl_params = generic_impl_params.to_slice_trim(&mut self.ast.mem);
        let ability_impl_id = self.ast.add_ability_impl(ParsedAbilityImplementation {
            ability_expr,
            generic_impl_params,
            self_type: target_type,
            functions,
            id: ParsedAbilityImplId::PENDING,
            span,
            compile_condition,
            typer_state: typer::DeclareOutcome::Parsed,
        });
        Ok(ability_impl_id)
    }

    fn expect_type_defn(
        &mut self,
        condition: Option<ParsedExprId>,
    ) -> ParseResult<ParsedTypeDefnId> {
        let (keyword_type, _) = self.expect_ident_chars("type")?;
        self.emit_semantic_token(keyword_type, SemanticTokenKind::Keyword);

        let mut flags = ParsedTypeDefnFlags::new(false);
        self.eat_modifiers("type", TYPE_MODIFIERS, |_, _, _| {
            flags.set_alias();
            Ok(())
        })?;

        let (name_token, name) = self.expect_ident()?;
        self.emit_semantic_token_mods(
            name_token,
            SemanticTokenKind::Type,
            SemanticToken::DEFINITION,
        );

        let mut type_params = self.ast.mem.new_list(0);
        if let Some(_type_params_open) = self.maybe_consume(K::OpenBracket) {
            self.eat_delimited(
                "Type arguments",
                &mut type_params,
                false,
                K::CloseBracket,
                Parser::expect_type_param,
            )?;
        };

        let equals = self.expect_kind(K::Equals)?;
        let type_expr = match self.parse_type_expression()? {
            Some(t) => t,
            None => return Err(self.error_expected("Type expression", equals)),
        };
        let type_params_handle = type_params.to_slice_trim(&mut self.ast.mem);
        let span = self.extend_tok_to_here(keyword_type);
        let name_span = self.tok_span(name_token);
        let type_defn_id = self.ast.add_type_defn(ParsedTypeDefn {
            name,
            value_expr: type_expr,
            span,
            name_span,
            type_params: type_params_handle,
            id: ParsedTypeDefnId::PENDING, // The id is set by add_typedefn
            flags,
            compile_condition: condition,
            typer_state: typer::DeclareOutcome::Parsed,
        });
        Ok(type_defn_id)
    }

    fn expect_namespace(
        &mut self,
        condition: Option<ParsedExprId>,
    ) -> ParseResult<ParsedNamespaceId> {
        let keyword = self.expect_kind(K::KeywordNs)?;
        self.emit_semantic_token(keyword, SemanticTokenKind::Keyword);
        let mut extern_provider: Option<ExternProvider> = None;
        let mut reload = false;
        self.eat_modifiers("ns", NS_MODIFIERS, |p, modifier, token| {
            match modifier {
                "lib" | "wasm-import" => {
                    p.eat_extern_provider(modifier, token, &mut extern_provider)?
                }
                "reload" => reload = true,
                _ => unreachable!(),
            }
            Ok(())
        })?;
        let is_type = if let Some(keyword_for) = self.maybe_consume(K::KeywordFor) {
            self.emit_semantic_token(keyword_for, SemanticTokenKind::Keyword);
            true
        } else {
            false
        };

        let (name_token, name) = self.expect_ident()?;
        let tmp_mark = self.ast.tmp.mark();
        let mut enclosing: List<(Token, StringId), ParsedTmp> = self.ast.tmp.new_list(4);
        let mut name_token = name_token;
        let mut name = name;

        if is_type {
            self.emit_semantic_token(name_token, SemanticTokenKind::Type);
        } else {
            self.emit_semantic_token_mods(
                name_token,
                SemanticTokenKind::Namespace,
                SemanticToken::DEFINITION,
            );
            while self.peek_kind() == K::Slash && !self.peek().is_whitespace_preceded() {
                self.advance();
                enclosing.push_grow(&mut self.ast.tmp, (name_token, name));
                (name_token, name) = self.expect_ident()?;
                self.emit_semantic_token_mods(
                    name_token,
                    SemanticTokenKind::Namespace,
                    SemanticToken::DEFINITION,
                );
            }
        }

        let is_braced = match self.peek() {
            t if t.kind == K::OpenBrace => {
                self.advance();
                true // namespace asdf {
            }
            t if t.kind == K::Semicolon => {
                self.advance();
                false // namespace asdf;
            }
            t if t.is_newline_preceded() => false, // namespace asdf <end of line>
            t => return Err(self.error_expected("{, ;, or line break", t)),
        };
        let terminator = if is_braced { K::CloseBrace } else { K::Eof };
        let definitions = self.parse_definitions(terminator);
        let span = self.extend_tok_to_here(keyword);
        let name_span = self.tok_span(name_token);
        let mut namespace_id = self.ast.add_namespace(ParsedNamespace {
            name,
            definitions,
            id: ParsedNamespaceId::PENDING,
            name_span,
            span,
            is_type_companion: is_type,
            extern_provider,
            reload,
            compile_condition: if enclosing.is_empty() { condition } else { None },
            typer_state: typer::DeclareOutcome::Parsed,
        });
        for (index, (token, name)) in enclosing.as_slice().iter().enumerate().rev() {
            let mut definitions = self.ast.mem.new_list(1);
            definitions.push(ParsedId::Namespace(namespace_id));
            namespace_id = self.ast.add_namespace(ParsedNamespace {
                name: *name,
                definitions: definitions.to_mlist(),
                id: ParsedNamespaceId::PENDING,
                name_span: self.tok_span(*token),
                span,
                is_type_companion: false,
                extern_provider: None,
                reload: false,
                compile_condition: if index == 0 { condition } else { None },
                typer_state: typer::DeclareOutcome::Parsed,
            });
        }
        self.ast.tmp.reset_to(tmp_mark);
        Ok(namespace_id)
    }

    pub fn parse_definitions(
        &mut self,
        terminator: TokenKind,
    ) -> kmem::MList<ParsedId, ParsedProgram> {
        let scratch_start = self.scratch_defns.len();
        loop {
            let t = self.peek();
            if t.kind == terminator {
                self.advance();
                break;
            }
            if t.kind == K::Eof {
                let back = self.peek_back();
                let e = self.error_expected(format!("a definition or {terminator}"), back);
                self.ast.errors.push(e);
                break;
            }
            let cursor_before = self.tokens.cursor_position();
            match self.expect_definition() {
                Ok(def) => self.scratch_defns.push(def),
                Err(e) => {
                    self.ast.errors.push(e);
                    if self.tokens.cursor_position() == cursor_before {
                        self.advance();
                    }
                    if !self.recover_to_definition(terminator) {
                        break;
                    }
                }
            }
        }
        let defns = &self.scratch_defns[scratch_start..];
        let mut definitions = self.ast.mem.new_list(defns.len() as u32);
        definitions.extend(defns);
        self.scratch_defns.truncate(scratch_start);
        definitions.to_mlist()
    }

    /// Scan to the next plausible definition start or `terminator`, leaving
    /// it unconsumed. returns false on EOF
    fn recover_to_definition(&mut self, terminator: TokenKind) -> bool {
        let mut depth: u32 = 0;
        loop {
            let t = self.peek();
            match t.kind {
                K::Eof => return false,
                k if k == terminator && depth == 0 => return true,
                K::OpenBrace | K::OpenParen | K::OpenBracket => {
                    depth += 1;
                    self.advance();
                }
                K::CloseBrace | K::CloseParen | K::CloseBracket => {
                    depth = depth.saturating_sub(1);
                    self.advance();
                }
                K::Hash
                | K::Dollar
                | K::KeywordUse
                | K::KeywordNs
                | K::KeywordLet
                | K::KeywordFn
                | K::KeywordAbility
                | K::KeywordImpl
                    if depth == 0 =>
                {
                    return true;
                }
                K::Ident if depth == 0 && matches!(self.token_chars(t), "macro" | "type") => {
                    return true;
                }
                _ => self.advance(),
            }
        }
    }

    fn expect_use(&mut self) -> ParseResult<ParsedUseId> {
        let use_token = self.expect_kind(K::KeywordUse)?;
        let mut exposed = false;
        self.eat_modifiers("use", USE_MODIFIERS, |_, _, _| {
            exposed = true;
            Ok(())
        })?;
        let namespaced_ident = self.expect_namespaced_ident()?;
        let next = self.peek();
        let next_chars = self.token_chars(next);
        let alias = if next_chars == "as" {
            self.advance();
            let (_, alias_ident) = self.expect_ident()?;
            Some(alias_ident)
        } else {
            None
        };
        let span = self.extend_tok_to_here(use_token);
        let parsed_use_id =
            self.ast.uses.add(ParsedUse { target: namespaced_ident, alias, exposed, span });
        Ok(parsed_use_id)
    }

    fn expect_defer(&mut self) -> ParseResult<ParsedDefer> {
        let defer_token = self.expect_kind(K::KeywordDefer)?;
        let (name, dot, after_dot) = self.peek_three();
        let binder = if name.kind == K::Ident
            && dot.is_kind_nonspaced(K::Dot)
            && after_dot.is_whitespace_preceded()
        {
            let (binder_token, binder) = self.expect_ident()?;
            self.emit_semantic_token_mods(
                binder_token,
                SemanticTokenKind::Variable,
                SemanticToken::DECLARATION,
            );
            self.advance();
            Some((binder, self.tok_span(binder_token)))
        } else {
            None
        };
        let expr = self.expect_expression()?;
        let span = self.extend_tok_to_here(defer_token);
        Ok(ParsedDefer { binder, expr, span })
    }
}

// Display
impl ParsedProgram {
    fn get_string(&self, id: StringId) -> &str {
        self.idents.get_string(id)
    }

    pub fn expr_id_to_string(&self, expr: ParsedExprId) -> String {
        let mut buffer = String::new();
        self.display_expr_id(&mut buffer, expr).unwrap();
        buffer
    }

    fn display_loop_label(&self, w: &mut impl Write, label: Option<StringId>) -> std::fmt::Result {
        if let Some(label) = label {
            w.write_str("@")?;
            self.display_ident(w, label)?;
            w.write_str(" ")?;
        }
        Ok(())
    }

    pub fn display_ident(&self, w: &mut impl Write, ident: StringId) -> std::fmt::Result {
        w.write_str(self.idents.get_string(ident))
    }

    pub fn display_expr_id(&self, w: &mut impl Write, expr: ParsedExprId) -> std::fmt::Result {
        match self.exprs.get(expr) {
            ParsedExpr::Builtin => w.write_str("builtin"),
            ParsedExpr::Zero => w.write_str(".0"),
            ParsedExpr::BinaryOp(op) => {
                w.write_str("(")?;
                self.display_expr_id(w, op.lhs)?;
                write!(w, " {} ", op.op_kind)?;
                self.display_expr_id(w, op.rhs)?;
                w.write_str(")")
            }
            ParsedExpr::Not(n) => {
                w.write_str("not ")?;
                self.display_expr_id(w, n.expr)
            }
            ParsedExpr::Literal(lit) => self.display_literal(w, lit),
            ParsedExpr::InterpolatedString(is) => {
                w.write_char('"')?;
                for part in self.mem.getn(is.parts) {
                    match part {
                        InterpolatedStringPart::String { string_id, .. } => {
                            w.write_str(self.get_string(*string_id))?
                        }
                        InterpolatedStringPart::Expr(expr_id, spec) => {
                            w.write_str("${")?;
                            self.display_expr_id(w, *expr_id)?;
                            if let Some(spec) = spec {
                                write!(w, "{spec}")?;
                            }
                            w.write_char('}')?;
                        }
                        InterpolatedStringPart::Hole { spec, span: _ } => {
                            w.write_str("${")?;
                            if let Some(spec) = spec {
                                write!(w, "{spec}")?;
                            }
                            w.write_char('}')?;
                        }
                    }
                }
                w.write_char('"')?;
                Ok(())
            }
            ParsedExpr::Call(call) => {
                self.display_qident(w, &call.name)?;
                self.display_type_args(w, call.type_args(&self.mem))?;
                w.write_str("(")?;
                for (index, arg) in self.mem.getn(call.args).iter().enumerate() {
                    if arg.is_explicit_context {
                        w.write_str("context ")?;
                    }
                    self.display_expr_id(w, arg.value)?;
                    let last = index == call.args.len() as usize - 1;
                    if !last {
                        w.write_str(", ")?;
                    }
                }
                w.write_str(")")?;
                Ok(())
            }
            ParsedExpr::CallOnExpr(call) => {
                w.write_str("(")?;
                self.display_expr_id(w, call.called_expr)?;
                w.write_str(")(")?;
                for (index, arg) in self.mem.getn(call.args).iter().enumerate() {
                    self.display_expr_id(w, arg.value)?;
                    let last = index == call.args.len() as usize - 1;
                    if !last {
                        w.write_str(", ")?;
                    }
                }
                w.write_str(")")?;
                Ok(())
            }
            ParsedExpr::Variable(var) => {
                self.display_qident(w, &var.name)?;
                Ok(())
            }
            ParsedExpr::FieldAccess(acc) => {
                self.display_expr_id(w, acc.base)?;
                w.write_str(".")?;
                self.display_ident(w, acc.field_name)?;
                Ok(())
            }
            ParsedExpr::Block(block) => w.write_fmt(format_args!("{:?}", block)),
            ParsedExpr::If(if_expr) => w.write_fmt(format_args!("{:?}", if_expr)),
            ParsedExpr::While(while_expr) => {
                w.write_str("while ")?;
                self.display_loop_label(w, while_expr.label)?;
                self.display_expr_id(w, while_expr.cond)?;
                write!(w, "{:?}", while_expr.body)?;
                Ok(())
            }
            ParsedExpr::Loop(loop_expr) => {
                w.write_str("loop ")?;
                self.display_loop_label(w, loop_expr.label)?;
                write!(w, "{:?}", loop_expr.body)?;
                Ok(())
            }
            ParsedExpr::Return(r) => {
                w.write_str("return")?;
                if let Some(value) = r.value {
                    w.write_str(" ")?;
                    self.display_expr_id(w, value)?;
                }
                Ok(())
            }
            ParsedExpr::Break(b) => {
                w.write_str("break ")?;
                self.display_loop_label(w, b.label)?;
                if let Some(value) = b.value {
                    self.display_expr_id(w, value)?;
                }
                Ok(())
            }
            ParsedExpr::Continue(c) => {
                w.write_str("continue ")?;
                self.display_loop_label(w, c.label)
            }
            ParsedExpr::Struct(struc) => {
                if let Some(ty) = struc.ty {
                    self.display_type_expr_id(ty, w)?;
                }
                w.write_str(".{ ")?;
                for (is_last, f) in self.mem.iter_with_is_last(struc.fields) {
                    self.display_ident(w, f.name)?;
                    match f.value {
                        StructValueFieldKind::Expr(expr) => {
                            w.write_str(" = ")?;
                            self.display_expr_id(w, expr)?;
                        }
                        StructValueFieldKind::Uninit => {
                            w.write_str(" = uninit")?;
                        }
                    };
                    if !is_last {
                        w.write_str(", ")?;
                    }
                }
                w.write_str(" }")?;
                Ok(())
            }
            ParsedExpr::ListLiteral(list) => {
                if let Some(ty) = list.ty {
                    self.display_type_expr_id(ty, w)?;
                    w.write_char('.')?;
                }
                self.display_bracketed_exprs(w, list.elements)
            }
            ParsedExpr::For(for_expr) => {
                w.write_fmt(format_args!("{:?}", self.mem.get(for_expr.inner)))
            }
            ParsedExpr::Variant(v) => {
                if let Some(ty) = v.ty {
                    self.display_type_expr_id(ty, w)?;
                }
                w.write_char(':')?;
                self.display_ident(w, v.variant_name)?;
                if let Some(payload) = v.payload.as_ref() {
                    w.write_str("(")?;
                    self.display_expr_id(w, *payload)?;
                    w.write_str(")")?;
                }
                Ok(())
            }
            ParsedExpr::Is(is_expr) => {
                self.display_expr_id(w, is_expr.target_expression)?;
                w.write_str(" is ")?;
                self.display_pattern_expression_id(is_expr.pattern, w)
            }
            ParsedExpr::Match(match_expr) => {
                w.write_str(if match_expr.is_static { "#if " } else { "if " })?;
                self.display_expr_id(w, match_expr.match_subject)?;
                w.write_str(" is {")?;
                for ParsedMatchCase { patterns, guard_condition_expr, expression } in
                    self.mem.getn(match_expr.cases)
                {
                    w.write_str("")?;
                    for (pattern_index, pattern_id) in
                        patterns.as_slice(&self.mem).iter().enumerate()
                    {
                        self.display_pattern_expression_id(*pattern_id, w)?;
                        let is_last = pattern_index == patterns.len() as usize - 1;
                        if !is_last {
                            w.write_str(" or ")?;
                        }
                    }
                    if let Some(guard_condition_expr) = guard_condition_expr {
                        w.write_str(" if ")?;
                        self.display_expr_id(w, *guard_condition_expr)?;
                    }
                    w.write_str(" -> ")?;
                    self.display_expr_id(w, *expression)?;
                    w.write_str(",\n")?;
                }
                w.write_str(" }")
            }
            ParsedExpr::Lambda(lambda) => {
                w.write_str("fn")?;
                if !lambda.captures.is_empty() {
                    w.write_char('[')?;
                    for (index, capture) in self.mem.getn(lambda.captures).iter().enumerate() {
                        if index > 0 {
                            w.write_str(", ")?;
                        }
                        self.display_ident(w, capture.name)?;
                        if capture.by_ref {
                            w.write_str(".&")?;
                        }
                    }
                    w.write_char(']')?;
                }
                w.write_char('(')?;
                for (index, arg) in self.mem.getn(lambda.arguments).iter().enumerate() {
                    self.display_ident(w, arg.binding)?;
                    if let Some(ty) = arg.ty {
                        w.write_str(": ")?;
                        self.display_type_expr_id(ty, w)?;
                    }
                    let last = index == lambda.arguments.len() as usize - 1;
                    if !last {
                        w.write_str(", ")?;
                    }
                }
                w.write_str(") ")?;
                self.display_expr_id(w, lambda.body)?;
                Ok(())
            }
            ParsedExpr::Static(stat) => {
                w.write_str("#static ")?;
                self.display_expr_id(w, stat.base_expr)?;
                Ok(())
            }
            ParsedExpr::Code(code) => {
                w.write_str("\\")?;
                w.write_str(self.sources.get_span_content(&self.mem, code.content))?;
                Ok(())
            }
            ParsedExpr::QualifiedAbilityFn(qfn) => {
                self.display_type_application(w, self.mem.get(qfn.ability_expr))?;
                w.write_char('@')?;
                self.display_type_expr_id(qfn.self_name, w)?;
                w.write_char('/')?;
                self.display_expr_id(w, qfn.fn_expr)?;
                Ok(())
            }
            ParsedExpr::TypeHint(th) => {
                self.display_expr_id(w, th.inner)?;
                w.write_str(": ")?;
                self.display_type_expr_id(th.ty, w)?;
                Ok(())
            }
            ParsedExpr::Index(index) => {
                self.display_expr_id(w, index.base)?;
                w.write_char('.')?;
                self.display_bracketed_exprs(w, index.elements)
            }
        }
    }

    fn display_bracketed_exprs(
        &self,
        w: &mut impl Write,
        exprs: AstSlice<ParsedExprId>,
    ) -> std::fmt::Result {
        w.write_char('[')?;
        for (i, expr) in self.mem.getn(exprs).iter().enumerate() {
            if i > 0 {
                w.write_str(", ")?;
            }
            self.display_expr_id(w, *expr)?;
        }
        w.write_char(']')
    }

    fn display_literal(&self, w: &mut impl Write, lit: &ParsedLiteral) -> std::fmt::Result {
        match lit {
            ParsedLiteral::Char(byte) => {
                w.write_char('\'')?;
                w.write_char(*byte as char)?;
                w.write_char('\'')
            }
            ParsedLiteral::Int(int_literal) => {
                if int_literal.is_negative {
                    w.write_char('-')?;
                }
                let magnitude = int_literal.magnitude;
                write!(w, "{magnitude}")?;
                match int_literal.suffix {
                    Some(suffix) => write!(w, "{suffix}"),
                    None => Ok(()),
                }
            }
            ParsedLiteral::Float { text_span } => w.write_str(self.get_span_content(*text_span)),
            ParsedLiteral::Bool(true) => w.write_str("true"),
            ParsedLiteral::Bool(false) => w.write_str("false"),
            ParsedLiteral::String(s) => {
                w.write_char('"')?;
                write!(w, "{}", s).unwrap();
                w.write_char('"')
            }
        }
    }

    fn display_type_args(
        &self,
        w: &mut impl Write,
        type_args: AstSlice<NamedTypeArg>,
    ) -> std::fmt::Result {
        if type_args.is_empty() {
            return Ok(());
        }
        w.write_str("[")?;
        for (index, ta) in self.mem.getn(type_args).iter().enumerate() {
            if index > 0 {
                w.write_str(", ")?;
            }
            if let Some(name) = ta.name {
                self.display_ident(w, name)?;
                w.write_str(" = ")?;
            }
            self.display_type_expr_id(ta.type_expr, w)?;
        }
        w.write_str("]")
    }

    fn display_qident(&self, w: &mut impl Write, ns_id: &QIdent) -> std::fmt::Result {
        if ns_id.has_path() {
            for ns in self.mem.getn(ns_id.path(&self.mem)).iter() {
                self.display_ident(w, ns.name)?;
                w.write_str("/")?;
            }
        }
        self.display_ident(w, ns_id.name)
    }

    fn display_type_application(
        &self,
        w: &mut impl Write,
        app: &TypeApplication,
    ) -> std::fmt::Result {
        self.display_qident(w, &app.name)?;
        self.display_type_args(w, app.args)
    }

    pub fn display_pattern_expression_id(
        &self,
        pattern_id: ParsedPatternId,
        f: &mut impl Write,
    ) -> std::fmt::Result {
        match self.patterns.get(pattern_id) {
            ParsedPattern::Literal(expr_id) => self.display_expr_id(f, *expr_id),
            ParsedPattern::Variable(name, _) => self.display_ident(f, *name),
            ParsedPattern::Wildcard(_) => f.write_str("_"),
            ParsedPattern::Struct(s) => {
                f.write_str(".{ ")?;
                for (index, (name, field_pattern)) in self.mem.getn(s.fields).iter().enumerate() {
                    if index > 0 {
                        f.write_str(", ")?;
                    }
                    self.display_ident(f, *name)?;
                    f.write_str(" = ")?;
                    self.display_pattern_expression_id(*field_pattern, f)?;
                }
                f.write_str(if s.all_fields { " }!" } else { " }" })
            }
            ParsedPattern::Sum(s) => {
                if let Some(sum_name) = s.sum_name {
                    self.display_ident(f, sum_name)?;
                }
                f.write_str(":")?;
                self.display_ident(f, s.variant_name)?;
                if let Some(payload) = s.payload_pattern {
                    f.write_str("(")?;
                    self.display_pattern_expression_id(payload, f)?;
                    f.write_str(")")?;
                }
                Ok(())
            }
            ParsedPattern::Reference(r) => {
                self.display_pattern_expression_id(r.inner, f)?;
                f.write_str("*")
            }
            ParsedPattern::Type(t) => {
                f.write_str("type[")?;
                self.display_type_expr_id(t.type_expr, f)?;
                f.write_str("](")?;
                self.display_pattern_expression_id(t.inner, f)?;
                f.write_str(")")
            }
        }
    }

    pub fn type_expr_to_string(&self, type_expr_id: ParsedTypeExprId) -> String {
        let mut buffer = String::new();
        self.display_type_expr_id(type_expr_id, &mut buffer).unwrap();
        buffer
    }

    pub fn display_type_expr_id(
        &self,
        ty_expr_id: ParsedTypeExprId,
        w: &mut impl Write,
    ) -> std::fmt::Result {
        match self.type_exprs.get(ty_expr_id) {
            ParsedTypeExpr::Struct(struct_type) => {
                match struct_type.record_kind {
                    ParsedRecordKind::Struct => {}
                    ParsedRecordKind::Union => w.write_str("union ")?,
                    ParsedRecordKind::Packed => w.write_str("packed ")?,
                }
                w.write_str("{ ")?;
                for (index, field) in self.mem.getn(struct_type.fields).iter().enumerate() {
                    if index > 0 {
                        w.write_str(", ")?;
                    }
                    self.display_ident(w, field.name)?;
                    w.write_str(": ")?;
                    self.display_type_expr_id(field.type_expr, w)?;
                }
                w.write_str(" }")
            }
            ParsedTypeExpr::TypeApplication(tapp) => self.display_type_application(w, tapp),
            ParsedTypeExpr::Optional(opt) => {
                w.write_str("?")?;
                self.display_type_expr_id(opt.base, w)?;
                Ok(())
            }
            ParsedTypeExpr::Reference(refer) => {
                w.write_str("*")?;
                self.display_type_expr_id(refer.base, w)?;
                Ok(())
            }
            ParsedTypeExpr::Sum(e) => {
                w.write_str("either")?;
                if let Some(tag_type) = e.tag_type {
                    w.write_str("(")?;
                    self.display_type_expr_id(tag_type, w)?;
                    if e.partial {
                        w.write_str(", partial")?;
                    }
                    w.write_str(")")?;
                }
                w.write_str(" { ")?;
                for (index, variant) in self.mem.getn(e.variants).iter().enumerate() {
                    if index > 0 {
                        w.write_str(", ")?;
                    }
                    self.display_ident(w, variant.tag_name)?;
                    if let Some(payload) = &variant.payload {
                        w.write_str("(")?;
                        self.display_type_expr_id(*payload, w)?;
                        w.write_str(")")?;
                    }
                    match variant.explicit_value {
                        None => {}
                        Some(ParsedVariantValue::Int(value)) => {
                            w.write_str(" = ")?;
                            self.display_literal(w, &ParsedLiteral::Int(value))?;
                        }
                        Some(ParsedVariantValue::Null) => w.write_str(" = null")?,
                    }
                }
                w.write_str(" }")
            }
            ParsedTypeExpr::MemberAccess(acc) => {
                self.display_type_expr_id(acc.base, w)?;
                match acc.member_kind {
                    TypeMemberAccessKind::Dot => w.write_str(".")?,
                    TypeMemberAccessKind::Colon => w.write_str(":")?,
                }
                self.display_ident(w, acc.member_name)
            }
            ParsedTypeExpr::Builtin(_builtin) => w.write_str("builtin"),
            ParsedTypeExpr::Function(fun) => {
                w.write_str("fn(")?;
                for (index, t) in self.mem.getn_lt(fun.params).iter().enumerate() {
                    self.display_type_expr_id(*t, w)?;
                    let last = index as u32 == fun.params.len() - 1;
                    if !last {
                        w.write_str(", ")?;
                    }
                }
                w.write_str(")")?;
                if let Some(return_type) = fun.return_type {
                    w.write_str(" -> ")?;
                    self.display_type_expr_id(return_type, w)?;
                }
                Ok(())
            }
            ParsedTypeExpr::TypeOf(tof) => {
                w.write_str("type-of(")?;
                self.display_expr_id(w, tof.target_expr)?;
                w.write_str(")")?;
                Ok(())
            }
            ParsedTypeExpr::SomeQuant(quant) => {
                w.write_str("some ")?;
                self.display_type_expr_id(quant.inner_type_expr, w)?;
                Ok(())
            }
            ParsedTypeExpr::Static(s) => {
                w.write_str("static ")?;
                self.display_type_expr_id(s.family_type_expr, w)?;
                Ok(())
            }
            ParsedTypeExpr::StaticLiteral(parsed_literal, _) => {
                self.display_literal(w, parsed_literal)?;
                Ok(())
            }
            ParsedTypeExpr::ExecStatic(es) => {
                w.write_str("#type ")?;
                self.display_expr_id(w, es.body_expr)?;
                Ok(())
            }
        }
    }

    pub fn display_stmt_id(&self, w: &mut impl Write, stmt_id: ParsedStmtId) -> std::fmt::Result {
        match self.stmts.get(stmt_id) {
            ParsedStmt::Use(use_stmt) => {
                let parsed_use = self.uses.get(use_stmt.use_id);
                w.write_str(if parsed_use.exposed { "use(expose) " } else { "use " })?;
                self.display_qident(w, &parsed_use.target)?;
                if let Some(alias) = parsed_use.alias {
                    w.write_str(" as ")?;
                    self.display_ident(w, alias)?;
                }
                Ok(())
            }
            ParsedStmt::Let(let_stmt) => {
                write!(
                    w,
                    "let{} {} = ",
                    if let_stmt.is_context() { "context " } else { " " },
                    self.idents.get_string(let_stmt.name)
                )?;
                match let_stmt.value {
                    None => w.write_str("uninit")?,
                    Some(value) => self.display_expr_id(w, value)?,
                };
                Ok(())
            }
            ParsedStmt::Require(require_stmt) => {
                write!(w, "require ")?;
                self.display_expr_id(w, require_stmt.condition_expr)?;
                if let Some(else_body) = require_stmt.else_body {
                    write!(w, " else ")?;
                    self.display_expr_id(w, else_body)?;
                }
                Ok(())
            }
            ParsedStmt::Assign(assgn) => {
                // <a> = <b>
                self.display_expr_id(w, assgn.lhs)?;
                write!(w, " = ")?;
                self.display_expr_id(w, assgn.rhs)?;
                Ok(())
            }
            ParsedStmt::Defer(defer) => {
                w.write_str("defer ")?;
                if let Some((binder, _)) = defer.binder {
                    self.display_ident(w, binder)?;
                    w.write_str(". ")?;
                }
                self.display_expr_id(w, defer.expr)?;
                Ok(())
            }
            ParsedStmt::LoneExpression(parsed_expression_id) => {
                self.display_expr_id(w, *parsed_expression_id)
            }
        }
    }

    pub fn stmt_id_to_string(&self, stmt_id: ParsedStmtId) -> String {
        let mut buffer = String::new();
        self.display_stmt_id(&mut buffer, stmt_id).unwrap();
        buffer
    }
}

impl ParsedProgram {
    /// Keeps the file's trivia; a lex error comes back with its span
    pub fn register_lexed_file(&mut self, file_id: FileId, lexed: &mut Lexed) -> ParseResult<()> {
        match lexed.error.take() {
            Some(e) => {
                let base = self.sources.get(file_id).base;
                let span = Span { global_start: base + e.start, len: e.len };
                Err(ParseError::Lex { message: e.message, span })
            }
            None => {
                let handle = self.mem.pushn(lexed.trivia.entries());
                self.sources.get_mut(file_id).trivia = handle;
                Ok(())
            }
        }
    }
}

/// To be used by the lsp or other tools that are
/// only interested in parsing a single file independently
pub fn parse_standalone(program_name: String, content: &str) -> (ParsedProgram, Lexed) {
    let mut ast = ParsedProgram::make();
    ast.set_name(&program_name);
    ast.collect_semantic_tokens = true;

    let program_name_id = ast.idents.intern(&program_name);
    let source_file_path = if std::path::Path::new(&program_name).is_absolute() {
        program_name_id
    } else {
        let directory = std::env::current_dir().unwrap();
        kpath::join_id(&ast.idents, &mut ast.tmp, directory.as_path(), program_name_id)
    };
    let source = SourceFile::make(&mut ast.mem, source_file_path, content);
    let file_id = ast.sources.add_file(source);
    let mut lexed = lex(content, Lexed::default());
    if let Err(e) = ast.register_lexed_file(file_id, &mut lexed) {
        ast.errors.push(e);
        return (ast, lexed);
    }

    let module_id = ModuleId::from_u32(1).unwrap();
    let module_ns_id = init_module(program_name_id, &mut ast);

    let mut parser = Parser::make_for_file(module_id, module_ns_id, &mut ast, &lexed, file_id);
    parser.parse_file_into_module();
    (ast, lexed)
}

#[cfg(test)]
pub fn test_parse_input(name: String, source: impl AsRef<str>) -> ParseResult<ParsedProgram> {
    let (ast, _) = parse_standalone(name, source.as_ref());
    if let Some(e) = ast.errors.first() {
        print_error(&ast, e);
        Err(e.clone())
    } else {
        Ok(ast)
    }
}
