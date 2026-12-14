// Copyright (C) 2025 Devin Rockwell
//
// This file is part of graphene.
//
// graphene is free software: you can redistribute it and/or modify
// it under the terms of the GNU Lesser General Public License as published by
// the Free Software Foundation, either version 3 of the License, or
// (at your option) any later version.
//
// graphene is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Lesser General Public License for more details.
//
// You should have received a copy of the GNU Lesser General Public License
// along with graphene.  If not, see <https://www.gnu.org/licenses/>.

//! The syntax tree the parser builds.
//!
//! Every node knows the span of source it came from, so later passes can
//! point at it. The large enums are split rustc-style into a struct holding
//! the span and a `…Kind` enum holding the rest. A node the source leaves
//! implicit, such as an omitted return type, has an empty span where it would
//! have been written.

use std::fmt;

use crate::source::Span;
use crate::token::Token;

#[derive(Debug, Clone, Default)]
pub struct Program<'a> {
    pub pragmas: Vec<Pragma<'a>>,
    pub declarations: Vec<Declaration<'a>>,
}

impl Program<'_> {
    /// An empty program.
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }
}

#[derive(Debug, Clone)]
pub struct Pragma<'a> {
    pub name: &'a Token,
    pub arguments: Vec<&'a Token>,
    /// From the `@@` through the arguments.
    pub span: Span,
}

impl<'a> Pragma<'a> {
    #[must_use]
    pub fn new(name: &'a Token, arguments: Vec<&'a Token>, span: Span) -> Self {
        Pragma {
            name,
            arguments,
            span,
        }
    }
}

/// A declaration: of an entity or component, a function, and so on. Its span
/// covers any decorators before it.
#[derive(Debug, Clone)]
pub struct Declaration<'a> {
    pub kind: DeclarationKind<'a>,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum DeclarationKind<'a> {
    Entity {
        decorators: Vec<Decorator<'a>>,
        entity: EntityDeclaration<'a>,
    },
    System {
        decorators: Vec<Decorator<'a>>,
        name: &'a Token,
        generics: Vec<Generic<'a>>,
        parameters: Vec<(&'a Token, Type<'a>)>,
        /// The `where` clause.
        requirements: Vec<Requirement<'a>>,
        body: Vec<Expression<'a>>,
    },
    Function {
        decorators: Vec<Decorator<'a>>,
        name: FunctionName<'a>,
        generics: Vec<Generic<'a>>,
        parameters: Vec<(&'a Token, Type<'a>)>,
        return_type: Type<'a>,
        /// The `where` clause.
        requirements: Vec<Requirement<'a>>,
        body: Vec<Expression<'a>>,
    },
    /// A named group of requirements.
    Constraint {
        decorators: Vec<Decorator<'a>>,
        name: &'a Token,
        generics: Vec<Generic<'a>>,
        requirements: Vec<Requirement<'a>>,
    },
    Extern {
        name: &'a Token,
        parameters: Vec<(&'a Token, Type<'a>)>,
        return_type: Type<'a>,
    },
    Decorator {
        name: &'a Token,
        body: Vec<Expression<'a>>,
    },
    Macro {
        name: &'a Token,
        body: Vec<Expression<'a>>,
    },
}

/// The name of a function: an identifier, or an operator such as `==`, which
/// may be several touching tokens.
#[derive(Debug, Clone)]
pub enum FunctionName<'a> {
    Name(&'a Token),
    Operator(&'a [Token]),
}

impl FunctionName<'_> {
    /// Where the name is written.
    #[must_use]
    pub fn span(&self) -> Span {
        match self {
            FunctionName::Name(token) => token.span,
            FunctionName::Operator(tokens) => tokens_span(tokens),
        }
    }
}

impl fmt::Display for FunctionName<'_> {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            FunctionName::Name(token) => f.write_str(token.value.as_str()),
            FunctionName::Operator(tokens) => write_tokens(f, tokens),
        }
    }
}

fn write_tokens(f: &mut fmt::Formatter, tokens: &[Token]) -> fmt::Result {
    tokens
        .iter()
        .try_for_each(|t| f.write_str(t.value.as_str()))
}

/// The span from the first of `tokens` to the last. Operators always have at
/// least one token; an empty list gives an empty span at 0.
fn tokens_span(tokens: &[Token]) -> Span {
    match (tokens.first(), tokens.last()) {
        (Some(first), Some(last)) => first.span.to(last.span),
        _ => Span::default(),
    }
}

#[derive(Debug, Clone)]
pub struct Generic<'a> {
    pub name: &'a Token,
    /// `T: A + B<S>`, which is short for `where A<T>, B<T, S>`. The arguments
    /// here are as written, without the leading `T`.
    pub constraints: Vec<Constraint<'a>>,
    pub span: Span,
}

/// A use of a named constraint, e.g. `Scale<T, S>`.
#[derive(Debug, Clone)]
pub struct Constraint<'a> {
    pub name: &'a Token,
    pub arguments: Vec<Type<'a>>,
    pub span: Span,
}

/// Something generic code needs from its type parameters. Listed in a `where`
/// clause or a `constraint` declaration.
#[derive(Debug, Clone)]
pub struct Requirement<'a> {
    pub kind: RequirementKind<'a>,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum RequirementKind<'a> {
    /// A function that must exist, e.g. `fn <(T, T) -> Bool`.
    Function {
        decorators: Vec<Decorator<'a>>,
        name: FunctionName<'a>,
        parameters: Vec<Type<'a>>,
        return_type: Type<'a>,
    },
    /// A field that must exist, e.g. `T.x: Int`.
    Field {
        generic: &'a Token,
        field: &'a Token,
        field_type: Type<'a>,
    },
    Constraint(Constraint<'a>),
}

#[derive(Debug, Clone)]
pub enum StorageType {
    Const,
    Dyn,
    Mut,
    Immut,
}

#[derive(Debug, Clone)]
pub enum EntityDeclaration<'a> {
    Entity {
        storage_type: StorageType,
        name: &'a Token,
        component_initializers: Vec<ComponentInitializer<'a>>,
    },
    Component {
        name: &'a Token,
        generics: Vec<Generic<'a>>,
        /// The `where` clause. Code that mentions the component can rely on
        /// these, and on its generics' constraints, without listing them.
        requirements: Vec<Requirement<'a>>,
        field_declarations: Vec<FieldDeclaration<'a>>,
    },
    Enum {
        name: &'a Token,
        generics: Vec<Generic<'a>>,
        /// The `where` clause, implied in the same way as a component's.
        requirements: Vec<Requirement<'a>>,
        variants: Vec<VariantDeclaration<'a>>,
    },
}

#[derive(Debug, Clone)]
pub struct ComponentInitializer<'a> {
    pub component: Type<'a>,
    pub fields: Vec<(Option<&'a Token>, Expression<'a>)>,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub struct FieldDeclaration<'a> {
    pub name: &'a Token,
    pub field_type: Type<'a>,
    /// What the field gets when an initializer leaves it out. Without one,
    /// every initializer must set it.
    pub default: Option<FieldDefault<'a>>,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum FieldDefault<'a> {
    /// `x: Int = 0`. An initializer may still set the field. Boxed, since an
    /// expression is much larger than `OnInit`.
    Value(Box<Expression<'a>>),
    /// `handle: OsHandle = onInit`. The component's onInit systems set the
    /// field, and initializers can't. `onInit` isn't a keyword, since it's
    /// also the decorator that marks those systems; it only means this
    /// right after a field's `=`.
    OnInit,
}

#[derive(Debug, Clone)]
pub enum VariantDeclaration<'a> {
    Basic(&'a Token),
    Tuple(&'a Token, Vec<Type<'a>>),
    Struct(&'a Token, Vec<(&'a Token, Type<'a>)>),
}

#[derive(Debug, Clone)]
pub struct Decorator<'a> {
    pub name: &'a Token,
    pub arguments: Vec<&'a Token>,
    /// From the `@` through the arguments.
    pub span: Span,
}

impl<'a> Decorator<'a> {
    #[must_use]
    pub fn new(name: &'a Token, arguments: Vec<&'a Token>, span: Span) -> Self {
        Decorator {
            name,
            arguments,
            span,
        }
    }
}

#[derive(Debug, Clone)]
pub struct Type<'a> {
    pub kind: TypeKind<'a>,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum TypeKind<'a> {
    Tuple(Vec<Type<'a>>),
    Array(Box<Type<'a>>, &'a Token), // Token is the size of the array
    Slice(Box<Type<'a>>),
    Pointer(Box<Type<'a>>),
    Option(Box<Type<'a>>),
    Map(Box<Type<'a>>, Box<Type<'a>>),
    Set(Box<Type<'a>>),
    Entity(&'a Token, Vec<Type<'a>>),
}

#[derive(Debug, Clone)]
pub struct Expression<'a> {
    pub kind: ExpressionKind<'a>,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum ExpressionKind<'a> {
    Declaration(Declaration<'a>),
    Drop(Box<Expression<'a>>),
    Add(Box<Expression<'a>>, ComponentInitializer<'a>),
    Remove(Box<Expression<'a>>, ComponentInitializer<'a>),
    For {
        variable: &'a Token,
        iterable: Box<Expression<'a>>,
        body: Vec<Expression<'a>>,
    },
    Break(Option<Box<Expression<'a>>>),
    Continue,
    While {
        condition: Box<Expression<'a>>,
        body: Vec<Expression<'a>>,
        else_body: Option<Vec<Expression<'a>>>,
    },
    Match {
        expression: Box<Expression<'a>>,
        cases: Vec<MatchArm<'a>>,
    },
    If {
        condition: Box<Expression<'a>>,
        body: Vec<Expression<'a>>,
        else_ifs: Vec<ElseIf<'a>>,
        else_body: Option<Vec<Expression<'a>>>,
    },
    /// `where Ordered<T> { ... } else where ... { ... } else { ... }`: runs
    /// the first branch whose requirements hold, chosen at instantiation.
    /// Each branch is checked with its requirements added.
    Specialize {
        branches: Vec<SpecializeBranch<'a>>,
        else_body: Option<Vec<Expression<'a>>>,
    },
    Assignment {
        lhs: Box<Expression<'a>>,
        rhs: Box<Expression<'a>>,
    },
    /// An operator expression with precedence not yet applied. The secondary
    /// parser resolves precedence and pairs enclosing operators.
    Operators(Vec<OperatorItem<'a>>),
    Reference(Box<Expression<'a>>),
    Dereference(Box<Expression<'a>>),
    /// A call of any expression: `f(x)`, `obj.method(x)`, `f()()`.
    Call {
        callee: Box<Expression<'a>>,
        arguments: Vec<Expression<'a>>,
    },
    MacroCall {
        name: &'a Token,
        arguments: Vec<&'a Token>,
    },
    Literal(&'a Token),
    ArrayLiteral(Vec<Expression<'a>>),
    TupleLiteral(Vec<Expression<'a>>),
    MapLiteral(Vec<(Expression<'a>, Expression<'a>)>),
    SetLiteral(Vec<Expression<'a>>),
    Variable(&'a Token),
    FieldAccess {
        base: Box<Expression<'a>>,
        field: &'a Token,
    },
}

/// An `elseif` branch of an `if`.
#[derive(Debug, Clone)]
pub struct ElseIf<'a> {
    pub condition: Expression<'a>,
    pub body: Vec<Expression<'a>>,
    pub span: Span,
}

/// One `where` or `else where` branch of a `Specialize`.
#[derive(Debug, Clone)]
pub struct SpecializeBranch<'a> {
    pub requirements: Vec<Requirement<'a>>,
    pub body: Vec<Expression<'a>>,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum OperatorItem<'a> {
    Operand(Expression<'a>),
    Operator(Operator<'a>),
}

/// The role of an operator, guessed by the primary parser from its position
/// and the spacing around it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OperatorRole {
    /// Before an operand. May also open a circumfix operator like `|x|`.
    Prefix,
    /// Between operands. May also open a postcircumfix operator like `a[i]`.
    Infix,
    /// Touches the operand before it but not the token after it, like the
    /// second `|` in `|x|`. Closes an enclosing operator.
    Closer,
}

/// One operator: a run of touching symbol tokens, e.g. `==` is two `=` tokens.
/// A run may hold several declared operators (e.g. the closers `]|`); the
/// secondary parser splits it.
#[derive(Debug, Clone)]
pub struct Operator<'a> {
    pub tokens: &'a [Token],
    pub role: OperatorRole,
}

impl Operator<'_> {
    /// Where the operator is written.
    #[must_use]
    pub fn span(&self) -> Span {
        tokens_span(self.tokens)
    }
}

impl fmt::Display for Operator<'_> {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write_tokens(f, self.tokens)
    }
}

#[derive(Debug, Clone)]
pub struct MatchArm<'a> {
    pub pattern: Pattern<'a>,
    pub body: Vec<Expression<'a>>,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub struct Pattern<'a> {
    pub kind: PatternKind<'a>,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum PatternKind<'a> {
    Wildcard,
    Literal(&'a Token),
    Binding {
        name: &'a Token,
        pattern: Box<Pattern<'a>>,
    },
    Enum {
        name: &'a Token,
        arguments: Vec<Pattern<'a>>,
    },
    Tuple(Vec<Pattern<'a>>),
    Entity(&'a Token, Vec<(&'a Token, Pattern<'a>)>),
    Array(Vec<Pattern<'a>>),
    Map(Vec<(Pattern<'a>, Pattern<'a>)>),
    Set(Vec<Pattern<'a>>),
    Guarded {
        pattern: Box<Pattern<'a>>,
        guard: Box<Expression<'a>>,
    },
}
