use crate::error::Spanned;

#[derive(Debug)]
pub struct Module<'a> {
    pub statements: Vec<Statement<'a>>,
}

#[derive(Debug)]
pub enum Statement<'a> {
    Assignment {
        left: Spanned<Expression<'a>>,
        type_: Option<Type<'a>>,
        right: Spanned<Expression<'a>>,
    },
    AssignmentBinary {
        op: BinaryOperator,
        left: Spanned<Expression<'a>>,
        right: Spanned<Expression<'a>>,
    },
    Enum(Enum<'a>),
    Expression(Spanned<Expression<'a>>),
    Extern(Signature<'a>),
    ForRange {
        index: &'a str,
        lower: Spanned<Expression<'a>>,
        upper: Spanned<Expression<'a>>,
        step: Option<Spanned<Expression<'a>>>,
        body: Vec<Statement<'a>>,
    },
    Function(Function<'a>),
    If {
        condition: Spanned<Expression<'a>>,
        true_: Vec<Statement<'a>>,
        false_: Vec<Statement<'a>>,
    },
    IncrementDecrement {
        value: Spanned<Expression<'a>>,
        op: IncrementDecrementOperator,
    },
    Print {
        fmt: Format<'a>,
    },
    Return {
        value: Spanned<Expression<'a>>,
    },
    Struct(Struct<'a>),
    While {
        condition: Spanned<Expression<'a>>,
        body: Vec<Statement<'a>>,
    },
}

#[derive(Debug)]
pub struct Enum<'a> {
    pub name: &'a str,
    pub variants: Vec<&'a str>,
}

#[derive(Debug)]
pub struct Function<'a> {
    pub signature: Signature<'a>,
    pub body: Vec<Statement<'a>>,
}

#[derive(Debug)]
pub struct Signature<'a> {
    pub name: &'a str,
    pub args: Vec<(Spanned<&'a str>, Type<'a>)>,
    pub return_type: Option<Type<'a>>,
}

#[derive(Debug)]
pub struct Struct<'a> {
    pub name: &'a str,
    pub args: Vec<(Spanned<&'a str>, Type<'a>)>,
    pub fields: Vec<(&'a str, Type<'a>)>,
}

#[derive(Clone, Debug)]
pub struct Type<'a> {
    pub segments: Vec<Spanned<TypeSegment<'a>>>,
}

#[derive(Clone, Debug)]
pub enum TypeSegment<'a> {
    Name(&'a str),
    Function(Vec<Type<'a>>),
}

impl<'a> Type<'a> {
    pub fn named(name: &'a str) -> Type<'a> {
        Type {
            segments: vec![Spanned::fake(TypeSegment::Name(name))],
        }
    }
}

#[derive(Clone, Debug)]
pub enum Expression<'a> {
    BinaryOperation(
        Spanned<BinaryOperator>,
        Box<(Spanned<Expression<'a>>, Spanned<Expression<'a>>)>,
    ),
    BoolLiteral(bool),
    Call(Spanned<&'a str>, Spanned<Vec<Spanned<Expression<'a>>>>),
    CallMethod(Box<Expression<'a>>, &'a str, Vec<Spanned<Expression<'a>>>),
    Index(Box<(Expression<'a>, Spanned<Expression<'a>>)>),
    ListLiteral(Vec<Spanned<Expression<'a>>>),
    ListRepeat(Box<(Spanned<Expression<'a>>, Spanned<Expression<'a>>)>),
    Literal(Spanned<i128>),
    New(Type<'a>),
    Field(Box<Expression<'a>>, Spanned<&'a str>),
    StringLiteral(Vec<&'a str>),
    UnaryOperation(UnaryOperator, Box<Spanned<Expression<'a>>>),
    Variable(Spanned<&'a str>),
}

#[derive(Debug, Copy, Clone)]
pub enum BinaryOperator {
    Add,
    Subtract,
    Multiply,
    Divide,
    Modulo,
    BitAnd,
    BitOr,
    Xor,
    ShiftLeft,
    ShiftRight,
    Less,
    LessOrEqual,
    Greater,
    GreaterOrEqual,
    Equal,
    NotEqual,
    LogicAnd,
    LogicOr,
}

#[derive(Debug, Copy, Clone)]
pub enum UnaryOperator {
    Negate,
    BitNot,
    LogicNot,
}

#[derive(Debug, Copy, Clone)]
pub enum IncrementDecrementOperator {
    Increment,
    Decrement,
}

#[derive(Debug)]
pub struct Format<'a> {
    pub segments: Vec<FormatSegment<'a>>,
}

#[derive(Debug)]
pub enum FormatSegment<'a> {
    Text(Vec<&'a str>),
    Variable(Spanned<&'a str>),
}

impl Type<'_> {
    pub fn is_type(&self) -> bool {
        self.segments.len() == 1 && matches!(self.segments[0].value, TypeSegment::Name("type"))
    }
}

impl std::fmt::Display for BinaryOperator {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use BinaryOperator::*;
        f.write_str(match self {
            Add => "add",
            Subtract => "subtract",
            Multiply => "multiply",
            Divide => "divide",
            Modulo => "modulo",
            BitAnd | LogicAnd => "and",
            BitOr | LogicOr => "or",
            Xor => "xor",
            ShiftLeft => "shift left",
            ShiftRight => "shift right",
            Less | LessOrEqual | Greater | GreaterOrEqual | Equal | NotEqual => "compare",
        })
    }
}
