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

use crate::source::Span;
use crate::symbol::Symbol;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TokenType {
    At,
    Const,
    Entity,
    Name,
    Operator,
    Lbrace,
    Rbrace,
    Lparen,
    Rparen,
    Comma,
    Equal,
    Enum,
    System,
    Fn,
    Extern,
    Decorator,
    Macro,
    For,
    In,
    Break,
    Continue,
    While,
    Match,
    If,
    Else,
    Constraint,
    Where,
    ElseIf,
    Dot,
    String,
    Char,
    True,
    False,
    Null,
    Integer,
    Float,
    Colon,
    Dyn,
    Mut,
    EOF,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Token {
    pub token_type: TokenType,
    /// The token's meaning: a name or keyword as written, or a literal's value
    /// with its escapes applied.
    pub value: Symbol,
    /// Where the token is, covering all of its text (e.g. a string literal's
    /// quotes). Empty for EOF.
    pub span: Span,
}

impl Token {
    #[must_use]
    pub fn new(token_type: TokenType, value: Symbol, span: Span) -> Self {
        Token {
            token_type,
            value,
            span,
        }
    }
}
