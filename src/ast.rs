use crate::errors::Span;
use crate::token::Token;

pub const PRIMITIVES: [&str; 12] = [
    "i8", "i16", "i32", "i64", "u8", "u16", "u32", "u64", "usize", "f32", "f64", "bool",
];

#[derive(Debug, Clone, PartialEq)]
pub struct TypeParameter {
    pub name: String,
    pub bound: Option<String>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Param<T = TypeSpec> {
    pub name: String,
    pub ty: T,
    pub mutable: bool,
}

#[derive(Debug, Clone, PartialEq)]
pub struct TraitMethod {
    pub name: String,
    pub params: Vec<Param>,
    pub return_type: Option<TypeSpec>,
}

#[derive(Debug, Clone, PartialEq)]
pub enum TypeSpec {
    Named(String),
    Generic {
        name: String,
        args: Vec<TypeSpec>,
    },
    IntLiteral(u64),
    Tuple(Vec<TypeSpec>),
    Pointer(Box<TypeSpec>),
    Optional(Box<TypeSpec>),
    Result(Box<TypeSpec>),
    Slice(Box<TypeSpec>),
    SliceMut(Box<TypeSpec>),
    Ref(Box<TypeSpec>),
    RefMut(Box<TypeSpec>),
    /// `fn(i32) i32`: what a closure parameter takes, with no return type
    /// for one that returns nothing.
    Fn(Vec<TypeSpec>, Option<Box<TypeSpec>>),
}

#[derive(Debug, Clone, Default)]
pub struct Program {
    pub statements: Vec<Statement>,
    /// What `#test { }` holds, part of the program only for `zeru test` and
    /// `zeru check`.
    pub tests: Vec<Statement>,
}

#[derive(Debug, Clone)]
pub struct Statement {
    pub kind: StatementKind,
    pub span: Span,
    pub is_pub: bool,
}

#[derive(Debug, Clone)]
pub enum StatementKind {
    Var {
        name: String,
        is_const: bool,
        value: Expression,
        type_annotation: Option<TypeSpec>,
    },
    VarTuple {
        names: Vec<Names>,
        is_const: bool,
        value: Expression,
    },
    Return(Option<Expression>),
    Break,
    Continue,
    While {
        cond: Expression,
        body: Box<Statement>,
    },
    ForIn {
        index: Option<String>,
        variable: Names,
        iterable: Expression,
        body: Box<Statement>,
    },
    Expression(Expression),
    Block(Vec<Statement>),
    Function {
        name: String,
        type_params: Vec<TypeParameter>,
        params: Vec<Param>,
        return_type: Option<TypeSpec>,
        body: Vec<Statement>,
    },
    Struct {
        name: String,
        type_params: Vec<TypeParameter>,
        fields: Vec<(String, TypeSpec)>,
        methods: Vec<Statement>,
    },
    Enum {
        name: String,
        variants: Vec<(String, Vec<TypeSpec>)>,
    },
    Trait {
        name: String,
        methods: Vec<TraitMethod>,
    },
    If {
        condition: Expression,
        then_branch: Box<Statement>,
        else_branch: Option<Box<Statement>>,
    },
    Import {
        path: Vec<String>,
        symbols: Option<Vec<String>>,
    },
}

#[derive(Debug, Clone)]
pub struct Expression {
    pub kind: ExpressionKind,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum ExpressionKind {
    Int(u64),
    Float(f64),
    StringLit(Vec<u8>),
    Boolean(bool),
    None,

    Identifier(String),

    Prefix {
        operator: Token,
        right: Box<Expression>,
    },

    Infix {
        left: Box<Expression>,
        operator: Token,
        right: Box<Expression>,
    },

    StructLiteral {
        name: String,
        fields: Vec<(String, Expression)>,
    },

    Call {
        function: Box<Expression>,
        type_args: Vec<TypeSpec>,
        arguments: Vec<Expression>,
    },

    Get {
        object: Box<Expression>,
        name: String,
    },
    ArrayLiteral(Vec<Expression>),
    VecLiteral(Vec<Expression>),
    VecRepeat {
        value: Box<Expression>,
        count: Box<Expression>,
    },
    Range {
        start: Box<Expression>,
        end: Box<Expression>,
        inclusive: bool,
    },
    ArrayRepeat {
        value: Box<Expression>,
        count: Box<Expression>,
    },
    Assign {
        target: Box<Expression>,
        operator: Token,
        value: Box<Expression>,
    },
    Index {
        left: Box<Expression>,
        index: Box<Expression>,
    },
    Slice {
        left: Box<Expression>,
        start: Option<Box<Expression>>,
        end: Option<Box<Expression>>,
        inclusive: bool,
    },
    Cast {
        left: Box<Expression>,
        target: TypeSpec,
    },
    Match {
        value: Box<Expression>,
        arms: Vec<MatchArm>,
    },
    If {
        condition: Box<Expression>,
        then: Box<Expression>,
        otherwise: Box<Expression>,
    },
    BorrowRef(Box<Expression>),
    BorrowRefMut(Box<Expression>),
    Dereference(Box<Expression>),
    Try {
        operator: Token,
        value: Box<Expression>,
    },
    Block(Vec<Statement>),
    Tuple(Vec<Expression>),
    Closure(Box<Closure>),
    InlineAsm {
        template: String,
        outputs: Vec<AsmOperand>,
        inputs: Vec<AsmOperand>,
        clobbers: Vec<String>,
        is_volatile: bool,
    },
}

/// A function without a name: `fn(x: i32) i32 { body }`, or `fn(x) x * 2`
/// with a body of one expression, which only a call's whole `argument`
/// may be. Each parameter may leave out its type, and may be `var`.
#[derive(Debug, Clone)]
pub struct Closure {
    pub params: Vec<Param<Option<TypeSpec>>>,
    pub return_type: Option<TypeSpec>,
    pub body: ClosureBody,
    pub argument: bool,
}

#[derive(Debug, Clone)]
pub enum ClosureBody {
    Block(Vec<Statement>),
    Expression(Box<Expression>),
}

/// What a `var`, `const` or `for` names: one name, `_` for a part left
/// out, or a tuple taken apart, as in `(a, b)` or `((x, y), _)`. A name in
/// a `var` tuple may carry its type.
#[derive(Debug, Clone)]
pub enum Names {
    One(String, Option<TypeSpec>),
    Skip,
    Tuple(Vec<Names>),
}

/// One arm of a `match`: its pattern, the condition it may add after `if`,
/// and its body.
#[derive(Debug, Clone)]
pub struct MatchArm {
    pub pattern: Pattern,
    pub guard: Option<Expression>,
    pub body: Expression,
}

/// What a `match` arm takes, with a grammar of its own.
#[derive(Debug, Clone)]
pub struct Pattern {
    pub kind: PatternKind,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum PatternKind {
    Default,
    Constant(Expression),
    Range(Expression, Expression),
    Binding(String),
    Payload { path: String, fields: Vec<Pattern> },
    Tuple(Vec<Pattern>),
    Or(Vec<Pattern>),
}

#[derive(Debug, Clone)]
pub struct AsmOperand {
    pub constraint: String,
    pub expr: Expression,
}

impl Statement {
    pub fn new(kind: StatementKind, span: Span) -> Self {
        Self {
            kind,
            span,
            is_pub: false,
        }
    }
}

impl Expression {
    pub fn new(kind: ExpressionKind, span: Span) -> Self {
        Self { kind, span }
    }
}

/// Dropped down its left operand in a loop, since `a + b + c ..` and
/// `a.b.c ..` nest one level per operator with no limit on how many.
impl Drop for Expression {
    fn drop(&mut self) {
        use ExpressionKind as E;
        let mut kind = std::mem::replace(&mut self.kind, E::None);
        while let E::Infix { left, .. }
        | E::Index { left, .. }
        | E::Slice { left, .. }
        | E::Cast { left, .. }
        | E::Call { function: left, .. }
        | E::Get { object: left, .. }
        | E::Try { value: left, .. } = &mut kind
        {
            kind = std::mem::replace(&mut left.kind, E::None);
        }
    }
}

impl std::fmt::Display for TypeSpec {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let join = |types: &[TypeSpec]| {
            types
                .iter()
                .map(ToString::to_string)
                .collect::<Vec<_>>()
                .join(", ")
        };
        let suffixed = |ty: &TypeSpec| match ty {
            TypeSpec::Pointer(_)
            | TypeSpec::Ref(_)
            | TypeSpec::RefMut(_)
            | TypeSpec::Optional(_)
            | TypeSpec::Result(_)
            | TypeSpec::Fn(..) => format!("({ty})"),
            _ => ty.to_string(),
        };
        match self {
            TypeSpec::Named(name) => write!(f, "{name}"),
            TypeSpec::Generic { name, args } => write!(f, "{name}<{}>", join(args)),
            TypeSpec::IntLiteral(value) => write!(f, "{value}"),
            TypeSpec::Tuple(parts) if parts.len() == 1 => write!(f, "({},)", parts[0]),
            TypeSpec::Tuple(parts) => write!(f, "({})", join(parts)),
            TypeSpec::Pointer(inner) => write!(f, "*{inner}"),
            TypeSpec::Optional(inner) => write!(f, "{}?", suffixed(inner)),
            TypeSpec::Result(inner) if **inner == TypeSpec::Tuple(Vec::new()) => write!(f, "!"),
            TypeSpec::Result(inner) => write!(f, "{}!", suffixed(inner)),
            TypeSpec::Slice(inner) if **inner == TypeSpec::Named("u8".into()) => write!(f, "str"),
            TypeSpec::Slice(inner) => write!(f, "&[{inner}]"),
            TypeSpec::SliceMut(inner) => write!(f, "&var [{inner}]"),
            TypeSpec::Ref(inner) => match inner.to_string() {
                s if s.starts_with('&') => write!(f, "& {s}"),
                s => write!(f, "&{s}"),
            },
            TypeSpec::RefMut(inner) => write!(f, "&var {inner}"),
            TypeSpec::Fn(params, Some(returns)) => write!(f, "fn({}) {returns}", join(params)),
            TypeSpec::Fn(params, None) => write!(f, "fn({})", join(params)),
        }
    }
}
