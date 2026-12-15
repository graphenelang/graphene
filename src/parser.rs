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

use bumpalo::Bump;
use unicode_segmentation::UnicodeSegmentation;

use crate::{
    ast::{
        ComponentInitializer, Constraint, Declaration, DeclarationKind, Decorator,
        EntityDeclaration, Expression, ExpressionKind, FieldDeclaration, FieldDefault,
        FunctionName, Generic, Operator, OperatorItem, OperatorRole, Pragma, Program, Requirement,
        RequirementKind, StorageType, Type, TypeKind,
    },
    diagnostic::{Diagnostic, codes},
    source::{SourceFile, Span},
    symbol::{Symbol, sym},
    token::{Token, TokenType},
};

/// True if `token` is punctuation or an operator, as opposed to a name,
/// keyword or literal.
fn is_symbol(token: &Token) -> bool {
    matches!(
        token.token_type,
        TokenType::Operator
            | TokenType::At
            | TokenType::Equal
            | TokenType::Colon
            | TokenType::Comma
            | TokenType::Dot
            | TokenType::Lparen
            | TokenType::Rparen
            | TokenType::Lbrace
            | TokenType::Rbrace
    )
}

/// True if `b` starts right after `a` with nothing between them.
fn touching(a: &Token, b: &Token) -> bool {
    a.span.end == b.span.start
}

fn is_space(grapheme: &str) -> bool {
    grapheme.chars().all(char::is_whitespace)
}

/// Every `(` and `{` in `tokens` that's never closed, outermost first. A
/// closer closes the nearest opener of its own kind, and one with no opener
/// is ignored.
///
/// `[` isn't tracked: outside array and slice types it's an operator, and it
/// may open a user-defined enclosing operator whose closer isn't `]`.
#[must_use]
pub fn unclosed_delimiters(tokens: &[Token]) -> Vec<&Token> {
    let opener_of = |closer: TokenType| match closer {
        TokenType::Rparen => Some(TokenType::Lparen),
        TokenType::Rbrace => Some(TokenType::Lbrace),
        _ => None,
    };
    tokens.iter().fold(Vec::new(), |mut open, token| {
        if matches!(token.token_type, TokenType::Lparen | TokenType::Lbrace) {
            open.push(token);
        } else if let Some(opener) = opener_of(token.token_type)
            && let Some(index) = open.iter().rposition(|t| t.token_type == opener)
        {
            open.truncate(index);
        }
        open
    })
}

/// Whether a `list` may have a separator after its last item.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Trailing {
    Allowed,
    Forbidden,
}

pub struct Parser<'a> {
    /// Always ends with an EOF token, which `current` never moves past.
    tokens: &'a [Token],
    /// The file the tokens came from, for the spacing around operators.
    file: &'a SourceFile,
    /// Where the syntax tree is allocated.
    arena: &'a Bump,
    current: usize,
    errors: Vec<Diagnostic>,
}

impl<'a> Parser<'a> {
    /// A parser over `tokens`, which were lexed from `file`. The syntax tree
    /// is allocated in `arena`.
    #[must_use]
    pub fn new(file: &'a SourceFile, tokens: &'a [Token], arena: &'a Bump) -> Self {
        Parser {
            tokens,
            file,
            arena,
            current: 0,
            errors: Vec::new(),
        }
    }

    // ---- allocation ----

    /// Moves `node` into the arena.
    fn alloc<T>(&self, node: T) -> &'a T {
        // The arena never runs `Drop`, so anything that needs it would leak.
        const { assert!(!std::mem::needs_drop::<T>()) };
        self.arena.alloc(node)
    }

    /// Moves `items` into the arena as a slice. They're collected in a `Vec`
    /// first because parsing an item allocates too; a list grown in the arena
    /// would leave a dead copy behind each time it was reallocated.
    fn slice<T>(&self, items: Vec<T>) -> &'a [T] {
        const { assert!(!std::mem::needs_drop::<T>()) };
        self.arena.alloc_slice_fill_iter(items)
    }

    // ---- token cursor ----

    /// The current token, or `None` at end of input.
    fn peek(&self) -> Option<&'a Token> {
        self.tokens
            .get(self.current)
            .filter(|t| t.token_type != TokenType::EOF)
    }

    /// The token after the current one, or `None` if that is end of input.
    fn peek_next(&self) -> Option<&'a Token> {
        self.peek()?;
        self.tokens
            .get(self.current + 1)
            .filter(|t| t.token_type != TokenType::EOF)
    }

    /// Consumes and returns the current token, or returns `None` at end of input.
    fn next(&mut self) -> Option<&'a Token> {
        let token = self.peek()?;
        self.current += 1;
        Some(token)
    }

    /// The current token, including EOF. Used for error positions.
    fn current_token(&self) -> &'a Token {
        &self.tokens[self.current]
    }

    /// The span from the token at index `start` through the last token
    /// consumed. Empty at that token if nothing has been consumed since.
    fn span_from(&self, start: usize) -> Span {
        let first = self.tokens[start].span;
        match self.current.checked_sub(1) {
            Some(last) if last >= start => first.to(self.tokens[last].span),
            _ => Span::empty_at(first.start),
        }
    }

    /// An empty span just after the last token consumed, where something the
    /// source left out would have gone.
    fn gap_here(&self) -> Span {
        self.current.checked_sub(1).map_or(Span::default(), |last| {
            self.tokens[last].span.shrink_to_end()
        })
    }

    /// True if the current token has type `token_type`.
    fn check(&self, token_type: TokenType) -> bool {
        self.peek().is_some_and(|t| t.token_type == token_type)
    }

    /// True if the current token is the operator `value`.
    fn check_op(&self, value: Symbol) -> bool {
        self.peek()
            .is_some_and(|t| t.token_type == TokenType::Operator && t.value == value)
    }

    /// True if the current token is the symbol `value`, whatever its token type
    /// (e.g. `)` is `Rparen` but `]` and `>` are `Operator`).
    fn check_symbol(&self, value: Symbol) -> bool {
        self.peek()
            .is_some_and(|t| is_symbol(t) && t.value == value)
    }

    /// True if the current and next tokens are the symbols `first` and
    /// `second` with nothing between them, e.g. `->` or `@@`.
    fn is_joined(&self, first: Symbol, second: Symbol) -> bool {
        let (Some(a), Some(b)) = (self.peek(), self.peek_next()) else {
            return false;
        };
        is_symbol(a) && is_symbol(b) && a.value == first && b.value == second && touching(a, b)
    }

    // ---- error helpers ----

    /// Records `diagnostic`.
    fn emit(&mut self, diagnostic: Diagnostic) {
        self.errors.push(diagnostic);
    }

    /// How `token` reads in a message, e.g. "`)`", "identifier `x`", or
    /// "end of file".
    fn describe(&self, token: &Token) -> String {
        let text = self.file.slice(token.span).unwrap_or(token.value.as_str());
        match token.token_type {
            TokenType::EOF => "end of file".to_owned(),
            TokenType::Name => format!("identifier `{text}`"),
            TokenType::String => format!("string literal `{text}`"),
            TokenType::Char => format!("character literal `{text}`"),
            TokenType::Integer | TokenType::Float => format!("number `{text}`"),
            _ if is_symbol(token) => format!("`{text}`"),
            _ => format!("keyword `{text}`"),
        }
    }

    /// Where an error at the current token should point. At the end of the
    /// file, that's just after the last token, not on whatever blank lines
    /// follow it.
    fn error_span(&self) -> Span {
        let token = self.current_token();
        if token.token_type == TokenType::EOF {
            self.tokens
                .len()
                .checked_sub(2)
                .map_or(token.span, |last| self.tokens[last].span.shrink_to_end())
        } else {
            token.span
        }
    }

    /// "{expected}, found …" at the current token, labeled with `expected`.
    /// `expected` reads like "expected `:`".
    fn expected_error(&self, expected: &str) -> Diagnostic {
        let found = self.describe(self.current_token());
        Diagnostic::error(format!("{expected}, found {found}")).primary(self.error_span(), expected)
    }

    /// Records `expected_error(expected)`.
    fn expected(&mut self, expected: &str) {
        self.emit(self.expected_error(expected));
    }

    /// Records that the file ended inside `opener`, which `closer` closes.
    /// Every other delimiter left open is labeled too, since the missing
    /// closer often belongs to an outer one.
    fn unclosed(&mut self, opener: &Token, closer: Symbol) {
        let diagnostic = Diagnostic::error("unclosed delimiter")
            .code(codes::UNCLOSED_DELIMITER)
            .primary(self.error_span(), format!("expected `{closer}`"))
            .secondary(opener.span, format!("unclosed `{}`", opener.value));
        let diagnostic = self
            .unclosed_openers()
            .into_iter()
            .filter(|other| other.span != opener.span)
            .fold(diagnostic, |diagnostic, other| {
                diagnostic.secondary(other.span, format!("unclosed `{}`", other.value))
            });
        self.emit(diagnostic);
    }

    /// Every `(` and `{` in the file that's never closed, outermost first.
    fn unclosed_openers(&self) -> Vec<&'a Token> {
        unclosed_delimiters(self.tokens)
    }

    /// Consumes `closer`, the match for `opener`. Otherwise records an error
    /// pointing at both, and fails.
    fn close(&mut self, opener: &'a Token, closer: Symbol) -> Result<&'a Token, ()> {
        if self.check_symbol(closer) {
            return self.next().ok_or(());
        }
        if self.peek().is_none() {
            self.unclosed(opener, closer);
        } else {
            let diagnostic = self
                .expected_error(&format!("expected `{closer}`"))
                .secondary(opener.span, format!("to close this `{}`", opener.value));
            self.emit(diagnostic);
        }
        Err(())
    }

    /// Like `peek`, but records `expected` and fails at end of input.
    fn peek_or_error(&mut self, expected: &str) -> Result<&'a Token, ()> {
        self.peek().ok_or_else(|| self.expected(expected))
    }

    /// Like `consume`, but leaves the token in place. For openers that `list`
    /// consumes itself.
    fn check_or_error(&mut self, token_type: TokenType, expected: &str) -> Result<&'a Token, ()> {
        match self.peek() {
            Some(token) if token.token_type == token_type => Ok(token),
            _ => {
                self.expected(expected);
                Err(())
            }
        }
    }

    /// Consumes the current token if it has type `token_type`. Otherwise
    /// records `expected` and fails.
    fn consume(&mut self, token_type: TokenType, expected: &str) -> Result<&'a Token, ()> {
        match self.peek() {
            Some(token) if token.token_type == token_type => {
                self.next();
                Ok(token)
            }
            _ => {
                self.expected(expected);
                Err(())
            }
        }
    }

    /// After an error in the top-level item starting at token index `start`,
    /// skips to the next top-level item. Braces are balanced from `start`, so
    /// declarations nested in the failed item are skipped with it.
    fn synchronize(&mut self, start: usize) {
        if self.current == start {
            self.next(); // always make progress
        }

        let depth_after = |depth: usize, token: &Token| match token.token_type {
            TokenType::Lbrace => depth + 1,
            TokenType::Rbrace => depth.saturating_sub(1),
            _ => depth,
        };
        let mut depth = self.tokens[start..self.current].iter().fold(0, depth_after);
        while let Some(token) = self.peek() {
            if depth == 0 && self.at_declaration_start() {
                break;
            }
            depth = depth_after(depth, token);
            self.next();
        }
    }

    /// True if the current token can start a top-level item. `const`, `dyn` and
    /// `mut` only count before `entity`, so a misplaced one (e.g. in a
    /// parameter list) isn't taken for a declaration.
    fn at_declaration_start(&self) -> bool {
        self.peek().is_some_and(|token| match token.token_type {
            TokenType::At
            | TokenType::Entity
            | TokenType::Fn
            | TokenType::Extern
            | TokenType::Enum
            | TokenType::System
            | TokenType::Decorator
            | TokenType::Macro
            | TokenType::Constraint => true,
            TokenType::Const | TokenType::Dyn | TokenType::Mut => self
                .peek_next()
                .is_some_and(|next| next.token_type == TokenType::Entity),
            _ => false,
        })
    }

    /// Parses `open item sep item sep ... close`, where `close` and
    /// `separator` are symbols such as `")"` and `","`. `trailing` says
    /// whether a separator may come right before `close`. The caller must have
    /// checked that the current token is the opening symbol.
    fn list<T>(
        &mut self,
        close: Symbol,
        separator: Symbol,
        trailing: Trailing,
        mut item: impl FnMut(&mut Self) -> Result<T, ()>,
    ) -> Result<&'a [T], ()> {
        let opener = self.current_token();
        self.next(); // consume the opening symbol

        let mut items = Vec::new();
        while !self.check_symbol(close) {
            if self.peek().is_none() {
                self.unclosed(opener, close);
                return Err(());
            }
            items.push(item(self)?);

            if self.check_symbol(separator) {
                let is_last = self
                    .peek_next()
                    .is_some_and(|t| is_symbol(t) && t.value == close);
                if is_last && trailing == Trailing::Forbidden {
                    let span = self.current_token().span;
                    self.emit(
                        Diagnostic::error(format!("trailing `{separator}` before `{close}`"))
                            .primary(span, "not allowed here")
                            .note("this list can't end with a separator")
                            .suggest(format!("remove the `{separator}`"), span, ""),
                    );
                    return Err(());
                }
                self.next(); // consume the separator
            } else if self.peek().is_none() {
                self.unclosed(opener, close);
                return Err(());
            } else if !self.check_symbol(close) {
                self.missing_separator(opener, separator, close);
                return Err(());
            }
        }
        self.next(); // consume the closing symbol
        Ok(self.slice(items))
    }

    /// Records that a list item was followed by neither its separator nor the
    /// list's closer. If what follows usually comes after the list, such as
    /// the `{` of a body, suggests closing the list.
    fn missing_separator(&mut self, opener: &Token, separator: Symbol, close: Symbol) {
        let mut diagnostic = self
            .expected_error(&format!("expected `{separator}` or `{close}`"))
            .secondary(opener.span, "list starts here");
        let found = self.current_token();
        let gap = Span::new(self.gap_here().start, found.span.start);
        let on_next_line = self.file.slice(gap).is_some_and(|text| text.contains('\n'));
        if found.token_type == TokenType::Lbrace || on_next_line {
            diagnostic = diagnostic.suggest(
                format!("close the list with `{close}`"),
                self.gap_here(),
                close.as_str(),
            );
        }
        self.emit(diagnostic);
    }

    /// Parses `item sep item sep ... item`, with at least one item and no
    /// opening or closing symbol. Stops after the first item that isn't
    /// followed by `separator`, so whatever ends the list is left for the
    /// caller. A trailing separator is an error from `item`.
    fn separated<T>(
        &mut self,
        separator: Symbol,
        mut item: impl FnMut(&mut Self) -> Result<T, ()>,
    ) -> Result<&'a [T], ()> {
        let mut items = vec![item(self)?];
        while self.check_symbol(separator) {
            self.next(); // consume the separator
            items.push(item(self)?);
        }
        Ok(self.slice(items))
    }

    // ---- grammar ----

    /// Parses the whole program.
    ///
    /// # Errors
    ///
    /// Returns every diagnostic found. After an error, parsing resumes at the
    /// next top-level item, so there's at most one per item.
    pub fn parse(mut self) -> Result<Program<'a>, Vec<Diagnostic>> {
        let program = self.program();

        if self.peek().is_some() {
            self.expected("expected end of file");
        }

        self.finish(program)
    }

    /// Parses the whole file as the body of an implicit function named
    /// `name`, with no parameters and a `()` return type. Top-level pragmas
    /// are allowed among the statements. Used for REPL entries.
    ///
    /// `name` needn't appear in the source. The REPL gives each entry a name
    /// that no identifier can spell, so it can't clash with a declaration.
    /// The function's span is the whole file.
    ///
    /// # Errors
    ///
    /// Returns every diagnostic found. After an error, parsing resumes at the
    /// next declaration, as in [`Parser::parse`].
    pub fn parse_body(mut self, name: &'a Token) -> Result<Program<'a>, Vec<Diagnostic>> {
        let mut pragmas = Vec::new();
        let mut body = Vec::new();
        while let Some(token) = self.peek() {
            let start = self.current;
            let result = match token.token_type {
                TokenType::Rbrace | TokenType::Rparen => {
                    self.unexpected_closer(token);
                    Err(())
                }
                TokenType::At if self.is_joined(sym::AT, sym::AT) => {
                    self.pragma().map(|pragma| pragmas.push(pragma))
                }
                _ => self.expression().map(|statement| body.push(statement)),
            };
            if result.is_err() {
                self.synchronize(start);
            }
        }

        let span = Span::new(self.file.start(), self.file.end());
        let function = Declaration {
            kind: DeclarationKind::Function {
                decorators: &[],
                name: FunctionName::Name(name),
                generics: &[],
                parameters: &[],
                return_type: Type {
                    kind: TypeKind::Tuple(&[]),
                    span: Span::empty_at(span.start),
                },
                requirements: &[],
                body: self.slice(body),
            },
            span,
        };
        let program = Program {
            pragmas: self.slice(pragmas),
            declarations: std::slice::from_ref(self.alloc(function)),
        };
        self.finish(program)
    }

    /// `program`, or every diagnostic recorded if there were any.
    fn finish(self, program: Program<'a>) -> Result<Program<'a>, Vec<Diagnostic>> {
        if self.errors.is_empty() {
            Ok(program)
        } else {
            Err(self.errors)
        }
    }

    /// Records that `token`, a `}` or `)`, closes nothing.
    fn unexpected_closer(&mut self, token: &Token) {
        self.emit(
            Diagnostic::error(format!("unexpected closing `{}`", token.value))
                .primary(token.span, "nothing here to close")
                .help("check that every opening delimiter before this is closed once"),
        );
    }

    fn program(&mut self) -> Program<'a> {
        let mut pragmas = Vec::new();
        let mut declarations = Vec::new();
        while let Some(token) = self.peek() {
            let start = self.current;
            let result = match token.token_type {
                TokenType::Rbrace | TokenType::Rparen => {
                    self.unexpected_closer(token);
                    Err(())
                }
                TokenType::Operator => {
                    self.expected("expected pragma or declaration");
                    Err(())
                }
                TokenType::At if self.is_joined(sym::AT, sym::AT) => {
                    self.pragma().map(|pragma| pragmas.push(pragma))
                }
                _ => self
                    .declaration()
                    .map(|declaration| declarations.push(declaration)),
            };
            if result.is_err() {
                self.synchronize(start);
            }
        }

        Program {
            pragmas: self.slice(pragmas),
            declarations: self.slice(declarations),
        }
    }

    /// `@@name(arguments)`. The caller must have checked for the `@@`.
    fn pragma(&mut self) -> Result<Pragma<'a>, ()> {
        let start = self.current;
        self.next();
        self.next(); // consume "@@"
        let name = self.consume(TokenType::Name, "expected pragma name")?;
        let arguments = self.raw_arguments()?;
        Ok(Pragma::new(name, arguments, self.span_from(start)))
    }

    /// `@name(arguments)`. The caller must have checked for the `@`.
    fn decorator(&mut self) -> Result<Decorator<'a>, ()> {
        let start = self.current;
        self.next(); // consume the @
        let name = self.consume(TokenType::Name, "expected decorator name")?;
        let arguments = self.raw_arguments()?;
        Ok(Decorator::new(name, arguments, self.span_from(start)))
    }

    /// Any decorators at the current token.
    fn decorators(&mut self) -> Result<&'a [Decorator<'a>], ()> {
        let mut decorators = Vec::new();
        while self.check(TokenType::At) {
            decorators.push(self.decorator()?);
        }
        Ok(self.slice(decorators))
    }

    /// An optional parenthesised argument list for a pragma or decorator,
    /// returned as the raw tokens between the parentheses. Nested parentheses
    /// are kept.
    fn raw_arguments(&mut self) -> Result<&'a [Token], ()> {
        if !self.check(TokenType::Lparen) {
            return Ok(&[]);
        }
        let opener = self.current_token();
        self.next(); // consume the opening parenthesis
        let start = self.current;

        let mut open_parens = 0;
        loop {
            let Some(token) = self.peek() else {
                self.unclosed(opener, sym::RPAREN);
                return Err(());
            };
            match token.token_type {
                TokenType::Lparen => open_parens += 1,
                TokenType::Rparen if open_parens == 0 => break,
                TokenType::Rparen => open_parens -= 1,
                _ => {}
            }
            self.next();
        }
        let arguments = &self.tokens[start..self.current];
        self.next(); // consume the closing parenthesis

        Ok(arguments)
    }

    fn declaration(&mut self) -> Result<Declaration<'a>, ()> {
        let start = self.current;
        let kind = self.declaration_kind()?;
        Ok(Declaration {
            kind,
            span: self.span_from(start),
        })
    }

    fn declaration_kind(&mut self) -> Result<DeclarationKind<'a>, ()> {
        let decorators = self.decorators()?;

        let current_token = self.current_token();
        match current_token.token_type {
            TokenType::Const | TokenType::Dyn | TokenType::Mut => {
                let storage = match current_token.token_type {
                    TokenType::Const => StorageType::Const,
                    TokenType::Dyn => StorageType::Dyn,
                    _ => StorageType::Mut,
                };
                self.next();
                if !self.check(TokenType::Entity) {
                    let diagnostic = self.expected_error("expected `entity`").secondary(
                        current_token.span,
                        format!("`{}` only applies to entities", current_token.value),
                    );
                    self.emit(diagnostic);
                    return Err(());
                }
                self.next(); // consume "entity"

                let mut entity = self.entity_or_component()?;
                if let EntityDeclaration::Entity { storage_type, .. } = &mut entity {
                    *storage_type = storage;
                }
                Ok(DeclarationKind::Entity { decorators, entity })
            }
            TokenType::Entity => {
                self.next();
                let entity = self.entity_or_component()?;
                Ok(DeclarationKind::Entity { decorators, entity })
            }
            TokenType::Fn => {
                self.next();
                self.function(decorators)
            }
            // Stopgap until these are parsed (REVIEW item 16).
            TokenType::Enum
            | TokenType::System
            | TokenType::Extern
            | TokenType::Macro
            | TokenType::Decorator
            | TokenType::Constraint => {
                self.emit(
                    Diagnostic::error(format!(
                        "{} declarations aren't supported yet",
                        current_token.value
                    ))
                    .primary(current_token.span, "not supported yet")
                    .note("the parser doesn't handle this kind of declaration yet"),
                );
                // Past the keyword, or recovery would stop at it again when
                // decorators came first.
                self.next();
                Err(())
            }
            _ => {
                self.expected("expected decorator or declaration");
                Err(())
            }
        }
    }

    fn entity_or_component(&mut self) -> Result<EntityDeclaration<'a>, ()> {
        let name = self.consume(TokenType::Name, "expected entity name")?;

        if self.check(TokenType::Lbrace) || self.check_op(sym::LT) {
            self.component(name)
        } else if self.check(TokenType::Equal) {
            self.next();
            self.entity(name)
        } else {
            let diagnostic = self
                .expected_error("expected `{`, `<`, or `=`")
                .help("a component's fields go in `{ … }`; an entity takes `= { … }`");
            self.emit(diagnostic);
            Err(())
        }
    }

    fn component(&mut self, name: &'a Token) -> Result<EntityDeclaration<'a>, ()> {
        let generics = if self.check_op(sym::LT) {
            self.list(sym::GT, sym::COMMA, Trailing::Allowed, Self::generic_item)?
        } else {
            &[]
        };

        let requirements = if self.check(TokenType::Where) {
            self.where_clause()?
        } else {
            &[]
        };

        self.check_or_error(TokenType::Lbrace, "expected `{`")?;

        let field_declarations = self.list(sym::RBRACE, sym::COMMA, Trailing::Allowed, |p| {
            let start = p.current;
            let name = p.consume(TokenType::Name, "expected field name")?;

            p.consume(TokenType::Colon, "expected `:`")?;

            let field_type = p.type_declaration()?;

            let default = if p.check(TokenType::Equal) {
                p.next();
                // `onInit` only counts when it's the whole default, so
                // `onInit + 1` is still an expression.
                let is_on_init = p
                    .peek()
                    .is_some_and(|t| t.token_type == TokenType::Name && t.value == sym::ON_INIT)
                    && p.peek_next().is_none_or(|t| {
                        t.token_type == TokenType::Comma || t.token_type == TokenType::Rbrace
                    });
                if is_on_init {
                    p.next();
                    Some(FieldDefault::OnInit)
                } else {
                    let value = p.expression()?;
                    Some(FieldDefault::Value(p.alloc(value)))
                }
            } else {
                None
            };

            Ok(FieldDeclaration {
                name,
                field_type,
                default,
                span: p.span_from(start),
            })
        })?;

        Ok(EntityDeclaration::Component {
            name,
            generics,
            field_declarations,
            requirements,
        })
    }

    fn where_clause(&mut self) -> Result<&'a [Requirement<'a>], ()> {
        self.next();

        self.separated(sym::COMMA, Self::requirement)
    }

    fn requirement(&mut self) -> Result<Requirement<'a>, ()> {
        let start = self.current;
        let kind = self.requirement_kind()?;
        Ok(Requirement {
            kind,
            span: self.span_from(start),
        })
    }

    fn requirement_kind(&mut self) -> Result<RequirementKind<'a>, ()> {
        let decorators = self.decorators()?;

        if let (Some(first), Some(last)) = (decorators.first(), decorators.last())
            && !self.check(TokenType::Fn)
        {
            let requirement = self.current_token();
            self.emit(
                Diagnostic::error("decorators on a requirement that isn't a function")
                    .code(codes::DECORATED_NON_FUNCTION_REQUIREMENT)
                    .primary(
                        first.span.to(last.span),
                        "decorators apply only to functions",
                    )
                    .secondary(requirement.span, "this requirement isn't a function")
                    .suggest(
                        "remove the decorators",
                        Span::new(first.span.start, requirement.span.start),
                        "",
                    ),
            );
            return Err(());
        }

        if let Some(token) = self.peek() {
            match token.token_type {
                TokenType::Fn => {
                    self.next();
                    let name = self.function_name()?;

                    self.check_or_error(TokenType::Lparen, "expected parameter list")?;
                    let parameters = self.list(
                        sym::RPAREN,
                        sym::COMMA,
                        Trailing::Allowed,
                        Self::type_declaration,
                    )?;

                    let return_type = self.return_type()?;

                    return Ok(RequirementKind::Function {
                        name,
                        decorators,
                        parameters,
                        return_type,
                    });
                }
                TokenType::Name => {
                    if let Some(d) = self.peek_next()
                        && d.token_type == TokenType::Dot
                    {
                        self.next();
                        self.next();

                        let field = self.consume(TokenType::Name, "expected field name")?;
                        self.consume(TokenType::Colon, "expected `:`")?;
                        let field_type = self.type_declaration()?;
                        return Ok(RequirementKind::Field {
                            generic: token,
                            field,
                            field_type,
                        });
                    }

                    return Ok(RequirementKind::Constraint(self.constraint()?));
                }
                _ => {
                    self.expected("expected `fn` or a name");
                    return Err(());
                }
            }
        }

        self.expected("expected requirement");
        Err(())
    }

    /// A function's name: an identifier, or a run of operator symbols.
    fn function_name(&mut self) -> Result<FunctionName<'a>, ()> {
        let token = self.peek_or_error("expected function name")?;
        if token.token_type == TokenType::Name {
            self.next();
            return Ok(FunctionName::Name(token));
        }
        let run = self.operator_run();
        if run > 0 {
            return Ok(FunctionName::Operator(
                self.next_operator(run, OperatorRole::Prefix).tokens,
            ));
        }
        if token.token_type == TokenType::Equal {
            // `operator_run` gives 0 for a lone `=`, since it's assignment.
            self.emit(
                Diagnostic::error("`=` can't be declared as a function")
                    .code(codes::ASSIGNMENT_AS_OPERATOR_NAME)
                    .primary(token.span, "a lone `=` is assignment")
                    .help("operators that contain `=`, such as `==` or `+=`, can be declared"),
            );
        } else {
            self.expected("expected function name");
        }
        Err(())
    }

    /// `-> Type`, or `()` with an empty span if there's no arrow.
    fn return_type(&mut self) -> Result<Type<'a>, ()> {
        if self.is_joined(sym::MINUS, sym::GT) {
            self.next();
            self.next(); // consume the ->
            self.type_declaration()
        } else {
            Ok(Type {
                kind: TypeKind::Tuple(&[]),
                span: self.gap_here(),
            })
        }
    }

    fn generic_item(&mut self) -> Result<Generic<'a>, ()> {
        let start = self.current;
        let name = self.consume(TokenType::Name, "expected name for generic")?;

        let constraints = if self.check(TokenType::Colon) {
            self.next();
            self.separated(sym::PLUS, Self::constraint)?
        } else {
            &[]
        };

        Ok(Generic {
            name,
            constraints,
            span: self.span_from(start),
        })
    }

    fn constraint(&mut self) -> Result<Constraint<'a>, ()> {
        let start = self.current;
        let name = self.consume(TokenType::Name, "expected constraint name")?;

        let arguments = if self.check_op(sym::LT) {
            self.list(
                sym::GT,
                sym::COMMA,
                Trailing::Allowed,
                Self::type_declaration,
            )?
        } else {
            &[]
        };

        Ok(Constraint {
            name,
            arguments,
            span: self.span_from(start),
        })
    }

    fn entity(&mut self, name: &'a Token) -> Result<EntityDeclaration<'a>, ()> {
        let opener = self.consume(TokenType::Lbrace, "expected `{`")?;
        let component_initializers = self.braced(opener, Self::component_initializer)?;

        Ok(EntityDeclaration::Entity {
            storage_type: StorageType::Immut,
            name,
            component_initializers,
        })
    }

    /// Items up to the `}` that closes `opener`, which has been consumed. The
    /// `}` is consumed too.
    fn braced<T>(
        &mut self,
        opener: &'a Token,
        mut item: impl FnMut(&mut Self) -> Result<T, ()>,
    ) -> Result<&'a [T], ()> {
        let mut items = Vec::new();
        while !self.check(TokenType::Rbrace) {
            if self.peek().is_none() {
                self.unclosed(opener, sym::RBRACE);
                return Err(());
            }
            items.push(item(self)?);
        }
        self.next(); // consume the closing brace
        Ok(self.slice(items))
    }

    fn component_initializer(&mut self) -> Result<ComponentInitializer<'a>, ()> {
        let start = self.current;
        let component = self.type_declaration()?;

        let fields = if self.check(TokenType::Lparen) {
            self.list(sym::RPAREN, sym::COMMA, Trailing::Allowed, |p| {
                let mut field_name = None;
                if p.check(TokenType::Name) {
                    field_name = p.next(); // consume the field name
                    p.consume(TokenType::Colon, "expected `:`")?;
                }
                Ok((field_name, p.expression()?))
            })?
        } else {
            &[]
        };

        Ok(ComponentInitializer {
            component,
            fields,
            span: self.span_from(start),
        })
    }

    fn type_declaration(&mut self) -> Result<Type<'a>, ()> {
        let start = self.current;
        let kind = self.type_kind()?;
        Ok(Type {
            kind,
            span: self.span_from(start),
        })
    }

    fn type_kind(&mut self) -> Result<TypeKind<'a>, ()> {
        let current_token = self.peek_or_error("expected type")?;
        match current_token.token_type {
            TokenType::Lparen => Ok(TypeKind::Tuple(self.list(
                sym::RPAREN,
                sym::COMMA,
                Trailing::Allowed,
                Self::type_declaration,
            )?)),
            TokenType::Operator if current_token.value == sym::LBRACKET => {
                self.next();
                let type_decl = self.type_declaration()?;
                if !self.check_op(sym::SEMICOLON) {
                    if self.check_op(sym::RBRACKET) {
                        self.next();
                        return Ok(TypeKind::Slice(self.alloc(type_decl)));
                    }
                    if self.peek().is_none() {
                        self.unclosed(current_token, sym::RBRACKET);
                    } else {
                        let diagnostic = self
                            .expected_error("expected `;` or `]`")
                            .secondary(current_token.span, "to close this `[`");
                        self.emit(diagnostic);
                    }
                    return Err(());
                }
                self.next(); // consume the semicolon

                let array_length = self.peek_or_error("expected array length")?;
                if !matches!(
                    array_length.token_type,
                    TokenType::Integer | TokenType::Name
                ) {
                    let diagnostic = self
                        .expected_error("expected array length")
                        .note("an array's length is a whole number or the name of a constant");
                    self.emit(diagnostic);
                    return Err(());
                }
                self.next();

                self.close(current_token, sym::RBRACKET)?;
                Ok(TypeKind::Array(self.alloc(type_decl), array_length))
            }
            TokenType::Name => {
                self.next();
                let generics = if self.check_op(sym::LT) {
                    self.list(
                        sym::GT,
                        sym::COMMA,
                        Trailing::Allowed,
                        Self::type_declaration,
                    )?
                } else {
                    &[]
                };
                Ok(TypeKind::Entity(current_token, generics))
            }
            TokenType::Operator if current_token.value == sym::STAR => {
                self.next(); // consume the *
                let pointee = self.type_declaration()?;
                Ok(TypeKind::Pointer(self.alloc(pointee)))
            }
            TokenType::Operator if current_token.value == sym::QUESTION => {
                self.next(); // consume the ?
                let inner = self.type_declaration()?;
                Ok(TypeKind::Option(self.alloc(inner)))
            }
            TokenType::Lbrace => {
                self.next(); // consume the {
                let key = self.type_declaration()?;
                if self.check(TokenType::Colon) {
                    self.next(); // consume the :
                } else if self.check(TokenType::Rbrace) {
                    self.next();
                    return Ok(TypeKind::Set(self.alloc(key)));
                } else if self.peek().is_none() {
                    self.unclosed(current_token, sym::RBRACE);
                    return Err(());
                } else {
                    let diagnostic = self
                        .expected_error("expected `:` or `}`")
                        .secondary(current_token.span, "in this map or set type")
                        .note("`{K}` is a set of `K`, and `{K: V}` maps `K` to `V`");
                    self.emit(diagnostic);
                    return Err(());
                }

                let value = self.type_declaration()?;
                self.close(current_token, sym::RBRACE)?;
                Ok(TypeKind::Map(self.alloc(key), self.alloc(value)))
            }
            _ => {
                self.expected("expected type");
                Err(())
            }
        }
    }

    fn function(&mut self, decorators: &'a [Decorator<'a>]) -> Result<DeclarationKind<'a>, ()> {
        let name = self.function_name()?;

        self.check_or_error(TokenType::Lparen, "expected `(`")?;
        let parameters = self.list(sym::RPAREN, sym::COMMA, Trailing::Allowed, |p| {
            let name = p.consume(TokenType::Name, "expected parameter name")?;
            p.consume(TokenType::Colon, "expected `:`")?;
            Ok((name, p.type_declaration()?))
        })?;

        let return_type = self.return_type()?;

        let opener = self.consume(TokenType::Lbrace, "expected `{`")?;
        let body = self.braced(opener, Self::expression)?;

        Ok(DeclarationKind::Function {
            name,
            decorators,
            generics: &[],
            requirements: &[],
            parameters,
            return_type,
            body,
        })
    }

    fn expression(&mut self) -> Result<Expression<'a>, ()> {
        let token = self.peek_or_error("expected expression")?;
        match token.token_type {
            TokenType::At
            | TokenType::Entity
            | TokenType::Fn
            | TokenType::Const
            | TokenType::Dyn
            | TokenType::Mut
            | TokenType::Extern
            | TokenType::Enum
            | TokenType::System
            | TokenType::Macro => {
                let declaration = self.declaration()?;
                let span = declaration.span;
                Ok(Expression {
                    kind: ExpressionKind::Declaration(declaration),
                    span,
                })
            }
            _ => self.assignment(),
        }
    }

    fn assignment(&mut self) -> Result<Expression<'a>, ()> {
        let left = self.operator_chain()?;

        let Some(equals) = self.peek().filter(|t| t.token_type == TokenType::Equal) else {
            return Ok(left);
        };
        self.next(); // consume the =

        if matches!(
            left.kind,
            ExpressionKind::Variable(..)
                | ExpressionKind::Dereference(..)
                | ExpressionKind::FieldAccess { .. }
        ) {
            let right = self.assignment()?;
            let span = left.span.to(right.span);
            Ok(Expression {
                kind: ExpressionKind::Assignment {
                    lhs: self.alloc(left),
                    rhs: self.alloc(right),
                },
                span,
            })
        } else {
            self.emit(
                Diagnostic::error("invalid assignment target")
                    .code(codes::INVALID_ASSIGNMENT_TARGET)
                    .primary(left.span, "can't assign to this")
                    .secondary(equals.span, "assignment here")
                    .note(
                        "only a variable (`x`), a dereference (`*p`), or a field (`a.b`) \
                         can be assigned to",
                    ),
            );
            Err(())
        }
    }

    /// Parses an operator expression into a flat chain of operands and
    /// operators, without applying precedence. Each operator's role comes from
    /// its position and spacing:
    ///
    /// - Where an operand is expected, every operator is prefix.
    /// - After an operand, an operator touching both neighbours or neither is
    ///   infix, one touching only the operand before it is a closer, and one
    ///   touching only the token after it starts the next expression.
    fn operator_chain(&mut self) -> Result<Expression<'a>, ()> {
        let start = self.current;
        let mut items = Vec::new();
        let mut expecting_operand = true;

        loop {
            let run = self.operator_run();
            if expecting_operand {
                if run == 1 && self.is_reference_operator() {
                    items.push(OperatorItem::Operand(self.reference()?));
                    expecting_operand = false;
                } else if run > 0 {
                    let operator = self.next_operator(run, OperatorRole::Prefix);
                    items.push(OperatorItem::Operator(operator));
                } else {
                    items.push(OperatorItem::Operand(self.call()?));
                    expecting_operand = false;
                }
            } else {
                if run == 0 {
                    break;
                }
                let first = self.current_token();
                let last = &self.tokens[self.current + run - 1];
                let role = match (!self.space_before(first), !self.space_after(last)) {
                    (true, false) => OperatorRole::Closer,
                    (false, true) => break, // prefix of the next expression
                    _ => OperatorRole::Infix,
                };
                items.push(OperatorItem::Operator(self.next_operator(run, role)));
                expecting_operand = role == OperatorRole::Infix;
            }
        }

        if let [OperatorItem::Operand(_)] = items.as_slice()
            && let Some(OperatorItem::Operand(operand)) = items.pop()
        {
            return Ok(operand);
        }
        Ok(Expression {
            kind: ExpressionKind::Operators(self.slice(items)),
            span: self.span_from(start),
        })
    }

    /// The number of tokens in the operator starting at the current token: a
    /// run of touching `Operator` and `Equal` tokens. A lone `=` is assignment,
    /// not an operator, so it gives 0.
    fn operator_run(&self) -> usize {
        let is_operator =
            |t: &Token| matches!(t.token_type, TokenType::Operator | TokenType::Equal);
        let mut len = 0;
        while let Some(token) = self.tokens.get(self.current + len) {
            if !is_operator(token)
                || (len > 0 && !touching(&self.tokens[self.current + len - 1], token))
            {
                break;
            }
            len += 1;
        }
        if len == 1 && self.current_token().token_type == TokenType::Equal {
            0
        } else {
            len
        }
    }

    /// Consumes `len` tokens as one operator with the given role.
    fn next_operator(&mut self, len: usize, role: OperatorRole) -> Operator<'a> {
        let tokens = self.tokens;
        let start = self.current;
        for _ in 0..len {
            self.next();
        }
        Operator {
            tokens: &tokens[start..start + len],
            role,
        }
    }

    /// True if the current token is a lone `&` or `*`.
    fn is_reference_operator(&self) -> bool {
        self.operator_run() == 1 && matches!(self.current_token().value, sym::AMPERSAND | sym::STAR)
    }

    /// `&x` or `*x`, which bind to the operand right after them.
    fn reference(&mut self) -> Result<Expression<'a>, ()> {
        let start = self.current;
        let Some(operator) = self.next() else {
            unreachable!("reference() is only called on & or *");
        };
        let operand = if self.is_reference_operator() {
            self.reference()?
        } else {
            self.call()?
        };
        let kind = if operator.value == sym::AMPERSAND {
            ExpressionKind::Reference(self.alloc(operand))
        } else {
            ExpressionKind::Dereference(self.alloc(operand))
        };
        Ok(Expression {
            kind,
            span: self.span_from(start),
        })
    }

    /// True if the source grapheme just before `token` is whitespace (a line
    /// break counts), or `token` starts the file.
    fn space_before(&self, token: &Token) -> bool {
        self.file
            .text_before(token.span.start)
            .graphemes(true)
            .next_back()
            .is_none_or(is_space)
    }

    /// True if the source grapheme just after `token` is whitespace (a line
    /// break counts), or `token` ends the file.
    fn space_after(&self, token: &Token) -> bool {
        self.file
            .text_after(token.span.end)
            .graphemes(true)
            .next()
            .is_none_or(is_space)
    }

    fn call(&mut self) -> Result<Expression<'a>, ()> {
        let start = self.current;
        let mut expr = self.primary()?;

        loop {
            let kind = if self.check(TokenType::Lparen) {
                let arguments =
                    self.list(sym::RPAREN, sym::COMMA, Trailing::Allowed, Self::expression)?;
                ExpressionKind::Call {
                    callee: self.alloc(expr),
                    arguments,
                }
            } else if self.check(TokenType::Dot) {
                self.next(); // consume the dot
                let field = self.consume(TokenType::Name, "expected field name")?;
                ExpressionKind::FieldAccess {
                    base: self.alloc(expr),
                    field,
                }
            } else {
                break;
            };
            expr = Expression {
                kind,
                span: self.span_from(start),
            };
        }

        Ok(expr)
    }

    fn primary(&mut self) -> Result<Expression<'a>, ()> {
        let token = self.peek_or_error("expected expression")?;
        let leaf = |kind| Expression {
            kind,
            span: token.span,
        };
        match token.token_type {
            TokenType::Integer
            | TokenType::Float
            | TokenType::String
            | TokenType::Char
            | TokenType::True
            | TokenType::False
            | TokenType::Null => {
                self.next();
                Ok(leaf(ExpressionKind::Literal(token)))
            }
            TokenType::Name => {
                self.next();
                Ok(leaf(ExpressionKind::Variable(token)))
            }
            TokenType::Lparen => {
                let start = self.current;
                self.next(); // consume the opening parenthesis
                let inner = self.expression()?;
                self.close(token, sym::RPAREN)?;
                // The parentheses only group, so the kind is the inner
                // expression's. The span takes them in, to match the source.
                Ok(Expression {
                    kind: inner.kind,
                    span: self.span_from(start),
                })
            }
            _ => {
                self.expected("expected expression");
                Err(())
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use bumpalo::Bump;

    use super::*;
    use crate::lexer::Lexer;
    use crate::source::{Location, SourceMap};

    /// Parses `body` as the body of a function and renders each statement
    /// compactly. Operator chains are wrapped in parentheses, with each
    /// operator's role marked as `:p` (prefix), `:i` (infix) or `:c` (closer).
    /// On failure, returns the error messages.
    fn parse_body(body: &str) -> Result<Vec<String>, Vec<String>> {
        let mut map = SourceMap::new();
        let id = map.add_file("test", format!("fn f() {{\n{body}\n}}"));
        let file = &map[id];
        let arena = Bump::new();
        let tokens = Lexer::new(file, &arena)
            .tokenize()
            .expect("source should lex");
        match Parser::new(file, tokens, &arena).parse() {
            Ok(program) => match program.declarations {
                [
                    Declaration {
                        kind: DeclarationKind::Function { body, .. },
                        ..
                    },
                ] => Ok(body.iter().map(render).collect()),
                other => panic!("expected one function, got {other:?}"),
            },
            Err(errors) => Err(errors.into_iter().map(|e| e.message).collect()),
        }
    }

    fn render(expression: &Expression) -> String {
        match &expression.kind {
            ExpressionKind::Variable(token) | ExpressionKind::Literal(token) => {
                token.value.to_string()
            }
            ExpressionKind::Operators(items) => {
                let items: Vec<String> = items
                    .iter()
                    .map(|item| match item {
                        OperatorItem::Operand(operand) => render(operand),
                        OperatorItem::Operator(operator) => {
                            let role = match operator.role {
                                OperatorRole::Prefix => "p",
                                OperatorRole::Infix => "i",
                                OperatorRole::Closer => "c",
                            };
                            format!("{operator}:{role}")
                        }
                    })
                    .collect();
                format!("({})", items.join(" "))
            }
            ExpressionKind::Assignment { lhs, rhs } => {
                format!("{} = {}", render(lhs), render(rhs))
            }
            ExpressionKind::Reference(operand) => format!("&{}", render(operand)),
            ExpressionKind::Dereference(operand) => format!("*{}", render(operand)),
            ExpressionKind::FieldAccess { base, field } => {
                format!("{}.{}", render(base), field.value)
            }
            ExpressionKind::Call { callee, arguments } => {
                let arguments: Vec<String> = arguments.iter().map(render).collect();
                format!("{}({})", render(callee), arguments.join(", "))
            }
            other => format!("{other:?}"),
        }
    }

    /// The expected result of a successful parse, for comparing against one.
    #[allow(
        clippy::unnecessary_wraps,
        reason = "builds the `Ok` that parse results are compared against"
    )]
    fn ok(statements: &[&str]) -> Result<Vec<String>, Vec<String>> {
        Ok(statements.iter().map(ToString::to_string).collect())
    }

    #[test]
    fn touching_operators_merge() {
        assert_eq!(parse_body("a == b"), ok(&["(a ==:i b)"]));
        assert_eq!(parse_body("a <= b"), ok(&["(a <=:i b)"]));
        assert_eq!(parse_body("a += b"), ok(&["(a +=:i b)"]));
        assert_eq!(parse_body("x=-1"), ok(&["(x =-:i 1)"]));
    }

    #[test]
    fn prefix_and_infix_roles() {
        assert_eq!(parse_body("a + b - -c"), ok(&["(a +:i b -:i -:p c)"]));
        assert_eq!(parse_body("-a - b"), ok(&["(-:p a -:i b)"]));
    }

    #[test]
    fn enclosing_operator_roles() {
        assert_eq!(
            parse_body("x = |a|\ny = 2"),
            ok(&["x = (|:p a |:c)", "y = 2"])
        );
        assert_eq!(parse_body("|a + b|"), ok(&["(|:p a +:i b |:c)"]));
        assert_eq!(parse_body("a[i] + 1"), ok(&["(a [:i i ]:c +:i 1)"]));
        assert_eq!(parse_body("⌊x⌋"), ok(&["(⌊:p x ⌋:c)"]));
        // Pairing is left to the secondary parser, so a stray closer parses.
        assert_eq!(parse_body("a- b"), ok(&["(a -:c)", "b"]));
    }

    #[test]
    fn entity_storage_types_in_function_bodies() {
        for (keyword, storage) in [("const", "Const"), ("dyn", "Dyn"), ("mut", "Mut")] {
            let statements = parse_body(&format!("{keyword} entity e = {{ Pos }}")).unwrap();
            assert_eq!(statements.len(), 1);
            assert!(statements[0].contains(&format!("storage_type: {storage},")));
        }
    }

    #[test]
    fn calls() {
        assert_eq!(parse_body("f(a, b)"), ok(&["f(a, b)"]));
        assert_eq!(parse_body("obj.method(a)"), ok(&["obj.method(a)"]));
        assert_eq!(parse_body("f()()"), ok(&["f()()"]));
        assert_eq!(parse_body("f(a).b(c)"), ok(&["f(a).b(c)"]));
    }

    #[test]
    fn assignment_targets() {
        assert_eq!(parse_body("*p = 1"), ok(&["*p = 1"]));
        assert_eq!(parse_body("a.b = c"), ok(&["a.b = c"]));
    }

    #[test]
    fn nodes_span_their_source() {
        let source = "@inline fn f(a: [Int; 3]) -> Map<K, V> {\n    x = (a + b).c(d)\n    &*y\n}\nfn g() { 1 }";
        let mut map = SourceMap::new();
        let id = map.add_file("test", source);
        let file = &map[id];
        let arena = Bump::new();
        let tokens = Lexer::new(file, &arena)
            .tokenize()
            .expect("source should lex");
        let program = Parser::new(file, tokens, &arena)
            .parse()
            .expect("source should parse");
        let text = |span: Span| file.slice(span).expect("spans are in the file");

        let [f, g] = program.declarations else {
            panic!("expected two declarations");
        };
        assert_eq!(text(f.span), source.split("\nfn g").next().unwrap());
        let DeclarationKind::Function {
            decorators,
            parameters,
            return_type,
            body,
            ..
        } = &f.kind
        else {
            panic!("expected a function");
        };
        assert_eq!(text(decorators[0].span), "@inline");
        assert_eq!(text(parameters[0].1.span), "[Int; 3]");
        assert_eq!(text(return_type.span), "Map<K, V>");

        assert_eq!(text(body[0].span), "x = (a + b).c(d)");
        let ExpressionKind::Assignment { rhs, .. } = &body[0].kind else {
            panic!("expected an assignment");
        };
        assert_eq!(text(rhs.span), "(a + b).c(d)");
        let ExpressionKind::Call { callee, .. } = &rhs.kind else {
            panic!("expected a call");
        };
        assert_eq!(text(callee.span), "(a + b).c");
        let ExpressionKind::FieldAccess { base, .. } = &callee.kind else {
            panic!("expected a field access");
        };
        assert_eq!(text(base.span), "(a + b)");
        assert_eq!(text(body[1].span), "&*y");

        // An omitted return type sits right after the parameter list.
        let DeclarationKind::Function { return_type, .. } = &g.kind else {
            panic!("expected a function");
        };
        assert!(return_type.span.is_empty());
        assert_eq!(
            &source[..return_type.span.start],
            &source[..source.len() - " { 1 }".len()]
        );
    }

    /// Parses `source` and renders the name of each top-level function.
    fn function_names(source: &str) -> Result<Vec<String>, Vec<String>> {
        let mut map = SourceMap::new();
        let id = map.add_file("test", source);
        let file = &map[id];
        let arena = Bump::new();
        let tokens = Lexer::new(file, &arena)
            .tokenize()
            .expect("source should lex");
        match Parser::new(file, tokens, &arena).parse() {
            Ok(program) => Ok(program
                .declarations
                .iter()
                .map(|declaration| match &declaration.kind {
                    DeclarationKind::Function { name, .. } => name.to_string(),
                    other => panic!("expected a function, got {other:?}"),
                })
                .collect()),
            Err(errors) => Err(errors.into_iter().map(|e| e.message).collect()),
        }
    }

    #[test]
    fn function_names_can_be_operators() {
        assert_eq!(function_names("fn f() { 1 }"), ok(&["f"]));
        assert_eq!(function_names("fn + (a: Int) { a }"), ok(&["+"]));
        assert_eq!(function_names("fn == (a: Int, b: Int) { a }"), ok(&["=="]));
        assert_eq!(function_names("fn <=(a: Int, b: Int) { a }"), ok(&["<="]));
        assert_eq!(function_names("fn [(a: Int, i: Int) { a }"), ok(&["["]));
        // A lone `=` is assignment, not an operator.
        let errors = function_names("fn = () { 1 }").unwrap_err();
        assert_eq!(errors[0], "`=` can't be declared as a function");
    }

    /// Parses `source`, which must fail, and returns `(line, message)` for
    /// each error.
    fn errors(source: &str) -> Vec<(usize, String)> {
        let mut map = SourceMap::new();
        let id = map.add_file("test", source);
        let file = &map[id];
        let arena = Bump::new();
        let tokens = Lexer::new(file, &arena)
            .tokenize()
            .expect("source should lex");
        Parser::new(file, tokens, &arena)
            .parse()
            .expect_err("source should not parse")
            .into_iter()
            .map(|e| (location(file, &e).line, e.message))
            .collect()
    }

    /// Where `error`'s primary label starts.
    fn location(file: &SourceFile, error: &Diagnostic) -> Location {
        let span = error.primary_span().expect("parser errors point somewhere");
        file.location(span.start)
    }

    #[test]
    fn one_error_per_mistake() {
        let one = |line, message: &str| vec![(line, message.to_owned())];

        // In a body, with more code and a nested declaration after it.
        assert_eq!(
            errors("fn f() {\n1 = 2\nfn g() { 3 }\nx = 4\n}\nfn h() { 5 }"),
            one(2, "invalid assignment target")
        );
        // Before the body, and in a nested block.
        assert_eq!(errors("fn f(a) { a }"), one(1, "expected `:`, found `)`"));
        assert_eq!(
            errors("fn f(a {Int}) { a }"),
            one(1, "expected `:`, found `{`")
        );
        assert_eq!(
            errors("fn f(mut a: Int) { a }"),
            one(1, "expected parameter name, found keyword `mut`")
        );
        assert_eq!(
            errors("fn f() { entity e = { 1 } }\nfn g() { 1 }"),
            one(1, "expected type, found number `1`")
        );
        // At the top level.
        assert_eq!(
            errors("} } x y\nfn f() { 1 }"),
            one(1, "unexpected closing `}`")
        );
        assert_eq!(
            errors("+ - x"),
            one(1, "expected pragma or declaration, found `+`")
        );
        assert_eq!(
            errors("enum E { A, B }\nfn f() { 1 }"),
            one(1, "enum declarations aren't supported yet")
        );
        // Also in a body, and after decorators.
        assert_eq!(
            errors("fn f() { system s() { 1 } }\nfn g() { 1 }"),
            one(1, "system declarations aren't supported yet")
        );
        assert_eq!(
            errors("@cfg(windows) extern f()\nfn g() { 1 }"),
            one(1, "extern declarations aren't supported yet")
        );
        for keyword in ["macro", "decorator", "constraint"] {
            assert_eq!(
                errors(&format!("{keyword} m {{ }}\nfn g() {{ 1 }}")),
                one(1, &format!("{keyword} declarations aren't supported yet"))
            );
        }
        // At the end of input.
        assert_eq!(
            errors("fn f() { a +"),
            one(1, "expected expression, found end of file")
        );
        assert_eq!(
            errors("@inline"),
            one(1, "expected decorator or declaration, found end of file")
        );
    }

    #[test]
    fn later_errors_are_still_reported() {
        assert_eq!(
            errors("fn f() { 1 = 2 }\nfn g(a) { a }\nfn h() { 1 }\n@@1"),
            vec![
                (1, "invalid assignment target".to_owned()),
                (2, "expected `:`, found `)`".to_owned()),
                (4, "expected pragma name, found number `1`".to_owned()),
            ]
        );
        // The token an error is on can start the next declaration.
        assert_eq!(
            errors("fn f()\nfn g() { 1 = 2 }"),
            vec![
                (2, "expected `{`, found keyword `fn`".to_owned()),
                (2, "invalid assignment target".to_owned()),
            ]
        );
    }

    #[test]
    fn list_separators() {
        // `<A + B>`: `+` separated, with no trailing separator.
        let parse = |source: &str, trailing| {
            let mut map = SourceMap::new();
            let id = map.add_file("test", source);
            let file = &map[id];
            let arena = Bump::new();
            let tokens = Lexer::new(file, &arena)
                .tokenize()
                .expect("source should lex");
            let mut parser = Parser::new(file, tokens, &arena);
            let result = parser.list(sym::GT, sym::PLUS, trailing, |p| {
                p.consume(TokenType::Name, "expected name")
            });
            match result {
                Ok(items) => Ok(items.iter().map(|t| t.value.to_string()).collect()),
                Err(()) => Err(parser
                    .errors
                    .iter()
                    .map(|e| format!("{}: {}", location(file, e).column, e.message))
                    .collect::<Vec<_>>()),
            }
        };
        let err = |message: &str| Err(vec![message.to_owned()]);

        for trailing in [Trailing::Allowed, Trailing::Forbidden] {
            assert_eq!(parse("<>", trailing), ok(&[]));
            assert_eq!(parse("<A>", trailing), ok(&["A"]));
            assert_eq!(parse("<A + B>", trailing), ok(&["A", "B"]));
            assert_eq!(
                parse("<A, B>", trailing),
                err("3: expected `+` or `>`, found `,`")
            );
            assert_eq!(parse("<A + B", trailing), err("7: unclosed delimiter"));
        }
        assert_eq!(parse("<A + B +>", Trailing::Allowed), ok(&["A", "B"]));
        assert_eq!(
            parse("<A + B +>", Trailing::Forbidden),
            err("8: trailing `+` before `>`")
        );
    }

    #[test]
    fn separated_items() {
        // The items of `A + B`, and the token left after them.
        let parse = |source: &str| {
            let mut map = SourceMap::new();
            let id = map.add_file("test", source);
            let file = &map[id];
            let arena = Bump::new();
            let tokens = Lexer::new(file, &arena)
                .tokenize()
                .expect("source should lex");
            let mut parser = Parser::new(file, tokens, &arena);
            let result =
                parser.separated(sym::PLUS, |p| p.consume(TokenType::Name, "expected name"));
            match result {
                Ok(items) => {
                    let items: Vec<&str> = items.iter().map(|t| t.value.as_str()).collect();
                    Ok((items.join(" "), parser.current_token().value.to_string()))
                }
                Err(()) => Err(parser
                    .errors
                    .iter()
                    .map(|e| format!("{}: {}", location(file, e).column, e.message))
                    .collect::<Vec<_>>()),
            }
        };
        let ok = |items: &str, next: &str| Ok((items.to_owned(), next.to_owned()));
        let err = |message: &str| Err(vec![message.to_owned()]);

        assert_eq!(parse("A"), ok("A", ""));
        assert_eq!(parse("A + B, U"), ok("A B", ","));
        assert_eq!(parse("A + B>"), ok("A B", ">"));
        assert_eq!(parse("A + >"), err("5: expected name, found `>`"));
        assert_eq!(parse(">"), err("1: expected name, found `>`"));
    }

    #[test]
    fn operator_errors() {
        let errors = parse_body("a +").unwrap_err();
        assert_eq!(errors[0], "expected expression, found `}`");

        let errors = parse_body("1 = 2").unwrap_err();
        assert_eq!(errors[0], "invalid assignment target");
    }

    /// Parses `source`, which must be one component declaration, and renders
    /// each field as `name: Type` or `name: Type = default`.
    fn component_fields(source: &str) -> Result<Vec<String>, Vec<String>> {
        let mut map = SourceMap::new();
        let id = map.add_file("test", source);
        let file = &map[id];
        let arena = Bump::new();
        let tokens = Lexer::new(file, &arena)
            .tokenize()
            .expect("source should lex");
        match Parser::new(file, tokens, &arena).parse() {
            Ok(program) => match program.declarations {
                [
                    Declaration {
                        kind:
                            DeclarationKind::Entity {
                                entity:
                                    EntityDeclaration::Component {
                                        field_declarations, ..
                                    },
                                ..
                            },
                        ..
                    },
                ] => Ok(field_declarations
                    .iter()
                    .map(|field| {
                        let declaration =
                            format!("{}: {}", field.name.value, render_type(&field.field_type));
                        match &field.default {
                            None => declaration,
                            Some(FieldDefault::OnInit) => format!("{declaration} = onInit"),
                            Some(FieldDefault::Value(value)) => {
                                format!("{declaration} = {}", render(value))
                            }
                        }
                    })
                    .collect()),
                other => panic!("expected one component, got {other:?}"),
            },
            Err(errors) => Err(errors.into_iter().map(|e| e.message).collect()),
        }
    }

    fn render_type(type_: &Type) -> String {
        let list = |items: &[Type]| items.iter().map(render_type).collect::<Vec<_>>().join(", ");
        match &type_.kind {
            TypeKind::Entity(name, []) => name.value.to_string(),
            TypeKind::Entity(name, arguments) => format!("{}<{}>", name.value, list(arguments)),
            TypeKind::Array(element, length) => {
                format!("[{}; {}]", render_type(element), length.value)
            }
            TypeKind::Slice(element) => format!("[{}]", render_type(element)),
            TypeKind::Tuple(elements) => format!("({})", list(elements)),
            other => format!("{other:?}"),
        }
    }

    #[test]
    fn component_fields_and_defaults() {
        assert_eq!(
            component_fields(
                "entity File {\n    name: String,\n    mode: WriteMode = Read,\n    handle: OsHandle = onInit,\n}"
            ),
            ok(&[
                "name: String",
                "mode: WriteMode = Read",
                "handle: OsHandle = onInit"
            ])
        );
        assert_eq!(component_fields("entity Tag {}"), ok(&[]));
        // No trailing comma, and a default that's an operator chain.
        assert_eq!(
            component_fields("entity P { x: Int = a + 1, y: Int = onInit }"),
            ok(&["x: Int = (a +:i 1)", "y: Int = onInit"])
        );
        assert_eq!(
            component_fields("entity G<T> { xs: [T; 3], m: Map<T, Int>, p: (T, T) }"),
            ok(&["xs: [T; 3]", "m: Map<T, Int>", "p: (T, T)"])
        );
        assert_eq!(
            component_fields("entity G<T: Ordered> where fn <(T, T) -> Bool, T.x: Int { x: T }"),
            ok(&["x: T"])
        );
    }

    #[test]
    fn on_init_only_as_the_whole_default() {
        assert_eq!(
            component_fields("entity C { n: Int = onInit + 1 }"),
            ok(&["n: Int = (onInit +:i 1)"])
        );
        assert_eq!(
            component_fields("entity C { n: Int = onInitCount }"),
            ok(&["n: Int = onInitCount"])
        );
    }

    #[test]
    fn component_field_errors() {
        let first = |source| component_fields(source).unwrap_err()[0].clone();
        assert_eq!(
            first("entity C { x Int }"),
            "expected `:`, found identifier `Int`"
        );
        assert_eq!(
            first("entity C { x: Int y: Int }"),
            "expected `,` or `}`, found identifier `y`"
        );
        assert_eq!(
            first("entity C { x: Int = }"),
            "expected expression, found `}`"
        );
        assert_eq!(
            first("entity C { x: Int, , }"),
            "expected field name, found `,`"
        );
        assert_eq!(
            first("entity C<T> x: Int"),
            "expected `{`, found identifier `x`"
        );
    }

    /// Parses `source`, which must be one component declaration, and renders
    /// its generics' constraints and its `where` clause.
    fn component_requirements(source: &str) -> Result<Vec<String>, Vec<String>> {
        let mut map = SourceMap::new();
        let id = map.add_file("test", source);
        let file = &map[id];
        let arena = Bump::new();
        let tokens = Lexer::new(file, &arena)
            .tokenize()
            .expect("source should lex");
        let render_constraint = |c: &Constraint| {
            if c.arguments.is_empty() {
                c.name.value.to_string()
            } else {
                let arguments: Vec<String> = c.arguments.iter().map(render_type).collect();
                format!("{}<{}>", c.name.value, arguments.join(", "))
            }
        };
        match Parser::new(file, tokens, &arena).parse() {
            Ok(program) => match program.declarations {
                [
                    Declaration {
                        kind:
                            DeclarationKind::Entity {
                                entity:
                                    EntityDeclaration::Component {
                                        generics,
                                        requirements,
                                        ..
                                    },
                                ..
                            },
                        ..
                    },
                ] => {
                    let generics = generics.iter().map(|g| {
                        let constraints: Vec<String> =
                            g.constraints.iter().map(render_constraint).collect();
                        format!("{}: {}", g.name.value, constraints.join(" + "))
                    });
                    let requirements = requirements.iter().map(|r| match &r.kind {
                        RequirementKind::Function {
                            name,
                            parameters,
                            return_type,
                            ..
                        } => {
                            let parameters: Vec<String> =
                                parameters.iter().map(render_type).collect();
                            format!(
                                "fn {name}({}) -> {}",
                                parameters.join(", "),
                                render_type(return_type)
                            )
                        }
                        RequirementKind::Field {
                            generic,
                            field,
                            field_type,
                        } => {
                            format!(
                                "{}.{}: {}",
                                generic.value,
                                field.value,
                                render_type(field_type)
                            )
                        }
                        RequirementKind::Constraint(c) => render_constraint(c),
                    });
                    Ok(generics.chain(requirements).collect())
                }
                other => panic!("expected one component, got {other:?}"),
            },
            Err(errors) => Err(errors.into_iter().map(|e| e.message).collect()),
        }
    }

    #[test]
    fn component_generics_and_where_clauses() {
        assert_eq!(
            component_requirements(
                "entity G<T: Ordered + Scale<Int>, S> where fn <(T, T) -> Bool, fn f(T), T.x: Int, Hash<S> { x: T }"
            ),
            ok(&[
                "T: Ordered + Scale<Int>",
                "S: ",
                "fn <(T, T) -> Bool",
                "fn f(T) -> ()",
                "T.x: Int",
                "Hash<S>",
            ])
        );
    }

    /// The implicit function's name in the `parse_body` tests.
    fn entry_name(map: &SourceMap) -> Token {
        let file = map.file(0).expect("the map has a file");
        Token::new(
            TokenType::Name,
            Symbol::intern("<repl:1>"),
            Span::empty_at(file.start()),
        )
    }

    /// Parses `source` with `parse_body`. Returns the number of pragmas and
    /// each statement of the implicit function, rendered. Checks the
    /// function's name, signature and span along the way.
    fn body_statements(source: &str) -> Result<(usize, Vec<String>), Vec<String>> {
        let mut map = SourceMap::new();
        let id = map.add_file("test", source);
        let name = entry_name(&map);
        let file = &map[id];
        let arena = Bump::new();
        let tokens = Lexer::new(file, &arena)
            .tokenize()
            .expect("source should lex");
        let program = Parser::new(file, tokens, &arena)
            .parse_body(&name)
            .map_err(|errors| errors.into_iter().map(|e| e.message).collect::<Vec<_>>())?;
        match program.declarations {
            [
                Declaration {
                    kind:
                        DeclarationKind::Function {
                            name: FunctionName::Name(function_name),
                            parameters,
                            return_type,
                            body,
                            ..
                        },
                    span,
                },
            ] => {
                assert_eq!(function_name.value.as_str(), "<repl:1>");
                assert!(parameters.is_empty());
                assert!(matches!(&return_type.kind, TypeKind::Tuple(types) if types.is_empty()));
                assert_eq!(*span, Span::new(file.start(), file.end()));
                Ok((program.pragmas.len(), body.iter().map(render).collect()))
            }
            other => panic!("expected one function, got {other:?}"),
        }
    }

    #[test]
    fn bodies_hold_statements_over_several_lines() {
        assert_eq!(body_statements(""), Ok((0, Vec::new())));
        assert_eq!(
            body_statements("x = 1\nf(\n  x,\n  2)\n*p = y"),
            Ok((
                0,
                vec![
                    "x = 1".to_owned(),
                    "f(x, 2)".to_owned(),
                    "*p = y".to_owned()
                ]
            ))
        );
    }

    #[test]
    fn bodies_hold_declarations_and_pragmas() {
        let (pragmas, statements) =
            body_statements("@@feature(x)\nfn f() {\n  1\n}\nentity e { x: Int }\nf()")
                .expect("source should parse");
        assert_eq!(pragmas, 1);
        assert_eq!(statements.len(), 3);
        assert!(statements[0].starts_with("Declaration"));
        assert!(statements[1].starts_with("Declaration"));
        assert_eq!(statements[2], "f()");
    }

    #[test]
    fn body_errors_recover_at_the_next_declaration() {
        assert_eq!(
            body_statements("}"),
            Err(vec!["unexpected closing `}`".to_owned()])
        );
        assert_eq!(
            body_statements("1 = 2\nfn f(a) { a }\nfn g() { 1 }"),
            Err(vec![
                "invalid assignment target".to_owned(),
                "expected `:`, found `)`".to_owned(),
            ])
        );
    }

    #[test]
    fn unclosed_delimiters_skip_square_brackets() {
        let mut map = SourceMap::new();
        let id = map.add_file("test", "fn [(a: Int) { (b [");
        let arena = Bump::new();
        let tokens = Lexer::new(&map[id], &arena)
            .tokenize()
            .expect("source should lex");
        let open: Vec<&str> = unclosed_delimiters(tokens)
            .into_iter()
            .map(|token| token.value.as_str())
            .collect();
        assert_eq!(open, ["{", "("]);
    }
}
