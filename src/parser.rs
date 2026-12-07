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

use unicode_segmentation::UnicodeSegmentation;

use crate::{
    ast::{
        ComponentInitializer, Constraint, Declaration, Decorator, EntityDeclaration, Expression,
        FieldDeclaration, FieldDefault, FunctionName, Generic, Operator, OperatorItem,
        OperatorRole, Pragma, Program, Requirement, StorageType, Type,
    },
    diagnostic::Diagnostic,
    token::{Token, TokenType},
};

/// True if `token` is punctuation or an operator, as opposed to a name,
/// keyword or literal. Symbol tokens are always one grapheme wide.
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

/// True if the single-grapheme token `b` starts right after `a` with nothing
/// between them.
fn touching(a: &Token, b: &Token) -> bool {
    a.line == b.line && b.column == a.column + 1
}

fn is_space(grapheme: &str) -> bool {
    grapheme.chars().all(char::is_whitespace)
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
    lines: Vec<&'a str>,
    current: usize,
    errors: Vec<Diagnostic>,
}

impl<'a> Parser<'a> {
    /// A parser over `tokens`, which were lexed from `source`. The source is
    /// kept to show lines in diagnostics.
    #[must_use]
    pub fn new(source: &'a str, tokens: &'a [Token]) -> Self {
        Parser {
            tokens,
            lines: source.split('\n').collect(),
            current: 0,
            errors: Vec::new(),
        }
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

    /// True if the current token has type `token_type`.
    fn check(&self, token_type: TokenType) -> bool {
        self.peek().is_some_and(|t| t.token_type == token_type)
    }

    /// True if the current token is the operator `value`.
    fn check_op(&self, value: &str) -> bool {
        self.peek()
            .is_some_and(|t| t.token_type == TokenType::Operator && t.value == value)
    }

    /// True if the current token is the symbol `value`, whatever its token type
    /// (e.g. `)` is `Rparen` but `]` and `>` are `Operator`).
    fn check_symbol(&self, value: &str) -> bool {
        self.peek()
            .is_some_and(|t| is_symbol(t) && t.value == value)
    }

    /// True if the current and next tokens are the single-grapheme symbols
    /// `first` and `second` with nothing between them, e.g. `->` or `@@`.
    /// Symbol tokens are always one grapheme wide, so touching means the second
    /// starts on the same line one column after the first.
    fn is_joined(&self, first: &str, second: &str) -> bool {
        let (Some(a), Some(b)) = (self.peek(), self.peek_next()) else {
            return false;
        };
        is_symbol(a) && is_symbol(b) && a.value == first && b.value == second && touching(a, b)
    }

    // ---- error helpers ----

    /// Records an error at the current token.
    fn error(&mut self, message: impl Into<String>) {
        let token = self.current_token();
        self.errors.push(Diagnostic::new(
            message,
            self.lines[token.line - 1],
            token.line,
            token.column,
        ));
    }

    /// Like `peek`, but records `message` and fails at end of input.
    fn peek_or_error(&mut self, message: &str) -> Result<&'a Token, ()> {
        self.peek().ok_or_else(|| self.error(message))
    }

    /// Like `consume`, but leaves the token in place. For openers that `list`
    /// consumes itself.
    fn check_or_error(&mut self, expected: TokenType, message: &str) -> Result<&'a Token, ()> {
        match self.peek() {
            Some(token) if token.token_type == expected => Ok(token),
            _ => {
                self.error(message);
                Err(())
            }
        }
    }

    /// Consumes the current token if it has type `expected`. Otherwise records
    /// `message` and fails.
    fn consume(&mut self, expected: TokenType, message: &str) -> Result<&'a Token, ()> {
        match self.peek() {
            Some(token) if token.token_type == expected => {
                self.next();
                Ok(token)
            }
            _ => {
                self.error(message);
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

    /// True if the current token is a comma. The separator for most `list`s.
    fn at_comma(&self) -> bool {
        self.check(TokenType::Comma)
    }

    /// Parses `open item sep item sep ... close`, where `close` is a symbol
    /// such as `")"`, `"]"` or `">"`. `is_separator` is true when the current
    /// token is a separator, and `trailing` says whether one may come right
    /// before `close`. The caller must have checked that the current token is
    /// the opening symbol.
    fn list<T>(
        &mut self,
        close: &str,
        is_separator: impl Fn(&Self) -> bool,
        trailing: Trailing,
        mut item: impl FnMut(&mut Self) -> Result<T, ()>,
    ) -> Result<Vec<T>, ()> {
        self.next(); // consume the opening symbol

        let mut items = Vec::new();
        while !self.check_symbol(close) {
            self.peek_or_error(&format!("expected closing {close}"))?;
            items.push(item(self)?);

            if is_separator(self) {
                let is_last = self
                    .peek_next()
                    .is_some_and(|t| is_symbol(t) && t.value == close);
                if is_last && trailing == Trailing::Forbidden {
                    self.error(format!("trailing separator not allowed before {close}"));
                    return Err(());
                }
                self.next(); // consume the separator
            } else if !self.check_symbol(close) {
                self.error(format!("expected separator or {close}"));
                return Err(());
            }
        }
        self.next(); // consume the closing symbol
        Ok(items)
    }

    /// Parses `item sep item sep ... item`, with at least one item and no
    /// opening or closing symbol. Stops after the first item that isn't
    /// followed by a separator, so whatever ends the list is left for the
    /// caller. A trailing separator is an error from `item`.
    fn separated<T>(
        &mut self,
        is_separator: impl Fn(&Self) -> bool,
        mut item: impl FnMut(&mut Self) -> Result<T, ()>,
    ) -> Result<Vec<T>, ()> {
        let mut items = vec![item(self)?];
        while is_separator(self) {
            self.next(); // consume the separator
            items.push(item(self)?);
        }
        Ok(items)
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
            self.error("expected end of file");
        }

        if self.errors.is_empty() {
            Ok(program)
        } else {
            Err(self.errors)
        }
    }

    fn program(&mut self) -> Program<'a> {
        let mut program = Program::new();
        while let Some(token) = self.peek() {
            let start = self.current;
            let result = match token.token_type {
                TokenType::Operator => {
                    self.error("expected pragma or declaration");
                    Err(())
                }
                TokenType::At if self.is_joined("@", "@") => {
                    self.next();
                    self.next(); // consume "@@"
                    self.pragma().map(|pragma| program.pragmas.push(pragma))
                }
                _ => self
                    .declaration()
                    .map(|declaration| program.declarations.push(declaration)),
            };
            if result.is_err() {
                self.synchronize(start);
            }
        }

        program
    }

    fn pragma(&mut self) -> Result<Pragma<'a>, ()> {
        let name = self.consume(TokenType::Name, "expected pragma name")?;
        let arguments = self.raw_arguments()?;
        Ok(Pragma::new(name, arguments))
    }

    fn decorator(&mut self) -> Result<Decorator<'a>, ()> {
        let name = self.consume(TokenType::Name, "expected decorator name")?;
        let arguments = self.raw_arguments()?;
        Ok(Decorator::new(name, arguments))
    }

    /// An optional parenthesised argument list for a pragma or decorator,
    /// returned as raw tokens. Nested parentheses are kept.
    fn raw_arguments(&mut self) -> Result<Vec<&'a Token>, ()> {
        let mut arguments = Vec::new();
        if !self.check(TokenType::Lparen) {
            return Ok(arguments);
        }
        self.next(); // consume the opening parenthesis

        let mut open_parens = 0;
        loop {
            let token = self.peek_or_error("expected closing parenthesis")?;
            match token.token_type {
                TokenType::Lparen => open_parens += 1,
                TokenType::Rparen if open_parens == 0 => break,
                TokenType::Rparen => open_parens -= 1,
                _ => {}
            }
            arguments.push(token);
            self.next();
        }
        self.next(); // consume the closing parenthesis

        Ok(arguments)
    }

    fn declaration(&mut self) -> Result<Declaration<'a>, ()> {
        let mut decorators = Vec::new();
        while self.check(TokenType::At) {
            self.next();
            decorators.push(self.decorator()?);
        }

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
                    self.error(format!(
                        "expected \"entity\" folowing \"{}\"",
                        current_token.value
                    ));
                    return Err(());
                }
                self.next(); // consume "entity"

                let mut entity = self.entity_or_component()?;
                if let EntityDeclaration::Entity { storage_type, .. } = &mut entity {
                    *storage_type = storage;
                }
                Ok(Declaration::Entity { decorators, entity })
            }
            TokenType::Entity => {
                self.next();
                let entity = self.entity_or_component()?;
                Ok(Declaration::Entity { decorators, entity })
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
                self.error(format!(
                    "{} declarations aren't supported yet",
                    current_token.value
                ));
                // Past the keyword, or recovery would stop at it again when
                // decorators came first.
                self.next();
                Err(())
            }
            _ => {
                self.error("expected decorator or declaration");
                Err(())
            }
        }
    }

    fn entity_or_component(&mut self) -> Result<EntityDeclaration<'a>, ()> {
        let name = self.consume(TokenType::Name, "expected entity name")?;

        if self.check(TokenType::Lbrace) || self.check_op("<") {
            self.component(name)
        } else if self.check(TokenType::Equal) {
            self.next();
            self.entity(name)
        } else {
            self.error("expected {, <, or =");
            Err(())
        }
    }

    fn component(&mut self, name: &'a Token) -> Result<EntityDeclaration<'a>, ()> {
        let generics = if self.check_op("<") {
            self.list(">", Self::at_comma, Trailing::Allowed, Self::generic_item)?
        } else {
            Vec::new()
        };

        let requirements = if self.check(TokenType::Where) {
            self.where_clause()?
        } else {
            Vec::new()
        };

        self.check_or_error(TokenType::Lbrace, "expected {")?;

        let field_declarations = self.list("}", Self::at_comma, Trailing::Allowed, |p| {
            let name = p.consume(TokenType::Name, "expected field name")?;

            p.consume(TokenType::Colon, "expected ':'")?;

            let field_type = p.type_declaration()?;

            let default = if p.check(TokenType::Equal) {
                p.next();
                // `onInit` only counts when it's the whole default, so
                // `onInit + 1` is still an expression.
                let is_on_init = p
                    .peek()
                    .is_some_and(|t| t.token_type == TokenType::Name && t.value == "onInit")
                    && p.peek_next().is_none_or(|t| {
                        t.token_type == TokenType::Comma || t.token_type == TokenType::Rbrace
                    });
                if is_on_init {
                    p.next();
                    Some(FieldDefault::OnInit)
                } else {
                    Some(FieldDefault::Value(p.expression()?))
                }
            } else {
                None
            };

            Ok(FieldDeclaration {
                name,
                field_type,
                default,
            })
        })?;

        Ok(EntityDeclaration::Component {
            name,
            generics,
            field_declarations,
            requirements,
        })
    }

    fn where_clause(&mut self) -> Result<Vec<Requirement<'a>>, ()> {
        self.next();

        self.separated(Self::at_comma, Self::requirement)
    }

    fn requirement(&mut self) -> Result<Requirement<'a>, ()> {
        let mut decorators = Vec::new();
        while self.check(TokenType::At) {
            self.next();
            decorators.push(self.decorator()?);
        }

        if !decorators.is_empty() && !self.check(TokenType::Fn) {
            self.error("decorators are invalid on non function constraints");
            return Err(());
        }

        if let Some(token) = self.peek() {
            match token.token_type {
                TokenType::Fn => {
                    self.next();
                    let token = self.peek_or_error("expected function name")?;
                    let run = self.operator_run();
                    let name = if token.token_type == TokenType::Name {
                        self.next();
                        FunctionName::Name(token)
                    } else if run > 0 {
                        FunctionName::Operator(self.next_operator(run, OperatorRole::Prefix).tokens)
                    } else {
                        self.error("expected function name");
                        return Err(());
                    };

                    self.check_or_error(TokenType::Lparen, "expected parameter list")?;
                    let parameters = self.list(
                        ")",
                        Self::at_comma,
                        Trailing::Allowed,
                        Self::type_declaration,
                    )?;

                    let return_type = if self.is_joined("-", ">") {
                        self.next();
                        self.next(); // consume the ->
                        self.type_declaration()?
                    } else {
                        Type::Tuple(Vec::new())
                    };

                    return Ok(Requirement::Function {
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
                        self.consume(TokenType::Colon, "expected :")?;
                        let field_type = self.type_declaration()?;
                        return Ok(Requirement::Field {
                            generic: token,
                            field,
                            field_type,
                        });
                    }

                    return Ok(Requirement::Constraint(self.constraint()?));
                }
                _ => {
                    self.error("expected fn or name");
                    return Err(());
                }
            }
        }

        self.error("expected requirement");
        Err(())
    }

    fn generic_item(&mut self) -> Result<Generic<'a>, ()> {
        let name = self.consume(TokenType::Name, "expected name for generic")?;

        let constraints = if self.check(TokenType::Colon) {
            self.next();
            self.separated(|p| p.check_op("+"), Self::constraint)?
        } else {
            Vec::new()
        };

        Ok(Generic { name, constraints })
    }
    fn constraint(&mut self) -> Result<Constraint<'a>, ()> {
        let name = self.consume(TokenType::Name, "expected constraiint name")?;

        let arguments = if self.check_op("<") {
            self.list(
                ">",
                Self::at_comma,
                Trailing::Allowed,
                Self::type_declaration,
            )?
        } else {
            Vec::new()
        };

        Ok(Constraint { name, arguments })
    }

    fn entity(&mut self, name: &'a Token) -> Result<EntityDeclaration<'a>, ()> {
        self.peek_or_error("expected entity value")?;
        self.consume(TokenType::Lbrace, "expected {")?;

        let mut component_initializers = Vec::new();
        while !self.check(TokenType::Rbrace) {
            self.peek_or_error("expected closing brace")?;
            component_initializers.push(self.component_initializer()?);
        }
        self.next(); // consume the closing brace

        Ok(EntityDeclaration::Entity {
            storage_type: StorageType::Immut,
            name,
            component_initializers,
        })
    }

    fn component_initializer(&mut self) -> Result<ComponentInitializer<'a>, ()> {
        self.peek_or_error("expected component initializer")?;
        let component = self.type_declaration()?;

        let mut fields = Vec::new();
        if self.check(TokenType::Lparen) {
            fields = self.list(")", Self::at_comma, Trailing::Allowed, |p| {
                let mut field_name = None;
                if p.check(TokenType::Name) {
                    field_name = p.next(); // consume the field name
                    p.consume(TokenType::Colon, "expected :")?;
                }
                Ok((field_name, p.expression()?))
            })?;
        }

        Ok(ComponentInitializer { component, fields })
    }

    fn type_declaration(&mut self) -> Result<Type<'a>, ()> {
        let current_token = self.peek_or_error("expected type declaration")?;
        match current_token.token_type {
            TokenType::Lparen => Ok(Type::Tuple(self.list(
                ")",
                Self::at_comma,
                Trailing::Allowed,
                Self::type_declaration,
            )?)),
            TokenType::Operator if current_token.value == "[" => {
                self.next();
                let type_decl = self.type_declaration()?;
                if !self.check_op(";") {
                    if self.check_op("]") {
                        self.next();
                        return Ok(Type::Slice(Box::new(type_decl)));
                    }
                    self.error("expected ; or ]");
                    return Err(());
                }
                self.next(); // consume the semicolon

                let array_length = self.peek_or_error("expected array length")?;
                if !matches!(
                    array_length.token_type,
                    TokenType::Integer | TokenType::Name
                ) {
                    self.error("expected array length");
                    return Err(());
                }
                self.next();

                if !self.check_op("]") {
                    self.error("expected ]");
                    return Err(());
                }
                self.next(); // consume the closing bracket
                Ok(Type::Array(Box::new(type_decl), array_length))
            }
            TokenType::Name => {
                self.next();
                let generics = if self.check_op("<") {
                    self.list(
                        ">",
                        Self::at_comma,
                        Trailing::Allowed,
                        Self::type_declaration,
                    )?
                } else {
                    Vec::new()
                };
                Ok(Type::Entity(current_token, generics))
            }
            TokenType::Operator if current_token.value == "*" => {
                self.next(); // consume the *
                Ok(Type::Pointer(Box::new(self.type_declaration()?)))
            }
            TokenType::Operator if current_token.value == "?" => {
                self.next(); // consume the ?
                Ok(Type::Option(Box::new(self.type_declaration()?)))
            }
            TokenType::Lbrace => {
                self.next(); // consume the {
                let key = self.type_declaration()?;
                let token = self.peek_or_error("expected : or }")?;
                match token.token_type {
                    TokenType::Rbrace => {
                        self.next();
                        return Ok(Type::Set(Box::new(key)));
                    }
                    TokenType::Colon => {
                        self.next(); // consume the :
                    }
                    _ => {
                        self.error("expected : or }");
                        return Err(());
                    }
                }

                self.peek_or_error("expected value type")?;
                let value = self.type_declaration()?;
                if !self.check(TokenType::Rbrace) {
                    self.error("expected closing }");
                    return Err(());
                }
                self.next(); // consume the closing }
                Ok(Type::Map(Box::new(key), Box::new(value)))
            }
            _ => {
                self.error("expected type declaration");
                Err(())
            }
        }
    }

    fn function(&mut self, decorators: Vec<Decorator<'a>>) -> Result<Declaration<'a>, ()> {
        let token = self.peek_or_error("expected function name")?;
        let run = self.operator_run();
        let name = if token.token_type == TokenType::Name {
            self.next();
            FunctionName::Name(token)
        } else if run > 0 {
            FunctionName::Operator(self.next_operator(run, OperatorRole::Prefix).tokens)
        } else {
            self.error("expected function name");
            return Err(());
        };

        if !self.check(TokenType::Lparen) {
            self.error("expected (");
            return Err(());
        }
        let parameters = self.list(")", Self::at_comma, Trailing::Allowed, |p| {
            let name = p.consume(TokenType::Name, "expected parameter name")?;
            p.consume(TokenType::Colon, "expected :")?;
            Ok((name, p.type_declaration()?))
        })?;

        let return_type = if self.is_joined("-", ">") {
            self.next();
            self.next(); // consume the ->
            self.type_declaration()?
        } else {
            Type::Tuple(Vec::new())
        };

        self.consume(TokenType::Lbrace, "expected {")?;

        let mut body = Vec::new();
        while !self.check(TokenType::Rbrace) {
            self.peek_or_error("expected closing }")?;
            body.push(self.expression()?);
        }
        self.next(); // consume the closing }

        Ok(Declaration::Function {
            name,
            decorators,
            generics: Vec::new(),
            requirements: Vec::new(),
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
            | TokenType::Macro => Ok(Expression::Declaration(self.declaration()?)),
            _ => self.assignment(),
        }
    }

    fn assignment(&mut self) -> Result<Expression<'a>, ()> {
        let left = self.operator_chain()?;

        if !self.check(TokenType::Equal) {
            return Ok(left);
        }
        self.next(); // consume the =

        if matches!(
            left,
            Expression::Variable(..) | Expression::Dereference(..) | Expression::FieldAccess { .. }
        ) {
            let right = self.assignment()?;
            Ok(Expression::Assignment {
                lhs: Box::new(left),
                rhs: Box::new(right),
            })
        } else {
            self.error("invalid assignment target");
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
        Ok(Expression::Operators(items))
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
        self.operator_run() == 1 && matches!(self.current_token().value.as_str(), "&" | "*")
    }

    /// `&x` or `*x`, which bind to the operand right after them.
    fn reference(&mut self) -> Result<Expression<'a>, ()> {
        let Some(operator) = self.next() else {
            unreachable!("reference() is only called on & or *");
        };
        let operand = if self.is_reference_operator() {
            self.reference()?
        } else {
            self.call()?
        };
        Ok(if operator.value == "&" {
            Expression::Reference(Box::new(operand))
        } else {
            Expression::Dereference(Box::new(operand))
        })
    }

    /// True if the source grapheme just before `token` is whitespace or the
    /// start of the line.
    fn space_before(&self, token: &Token) -> bool {
        token.column == 1
            || self
                .grapheme(token.line, token.column - 2)
                .is_none_or(is_space)
    }

    /// True if the source grapheme just after the single-grapheme `token` is
    /// whitespace or the end of the line.
    fn space_after(&self, token: &Token) -> bool {
        self.grapheme(token.line, token.column).is_none_or(is_space)
    }

    /// The grapheme at 0-based `index` on 1-based source line `line`.
    fn grapheme(&self, line: usize, index: usize) -> Option<&'a str> {
        self.lines.get(line - 1)?.graphemes(true).nth(index)
    }

    fn call(&mut self) -> Result<Expression<'a>, ()> {
        let mut expr = self.primary()?;

        loop {
            if self.check(TokenType::Lparen) {
                let arguments =
                    self.list(")", Self::at_comma, Trailing::Allowed, Self::expression)?;
                expr = Expression::Call {
                    callee: Box::new(expr),
                    arguments,
                };
            } else if self.check(TokenType::Dot) {
                self.next(); // consume the dot
                let field = self.consume(TokenType::Name, "expected field name")?;
                expr = Expression::FieldAccess {
                    base: Box::new(expr),
                    field,
                };
            } else {
                break;
            }
        }

        Ok(expr)
    }

    fn primary(&mut self) -> Result<Expression<'a>, ()> {
        let token = self.peek_or_error("expected expression")?;
        match token.token_type {
            TokenType::Integer
            | TokenType::Float
            | TokenType::String
            | TokenType::Char
            | TokenType::True
            | TokenType::False
            | TokenType::Null => {
                self.next();
                Ok(Expression::Literal(token))
            }
            TokenType::Name => {
                self.next();
                Ok(Expression::Variable(token))
            }
            TokenType::Lparen => {
                self.next(); // consume the opening parenthesis
                let expr = self.expression()?;
                self.consume(TokenType::Rparen, "expected closing parenthesis")?;
                Ok(expr)
            }
            _ => {
                self.error("expected expression");
                Err(())
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lexer::Lexer;

    /// Parses `body` as the body of a function and renders each statement
    /// compactly. Operator chains are wrapped in parentheses, with each
    /// operator's role marked as `:p` (prefix), `:i` (infix) or `:c` (closer).
    /// On failure, returns the error messages.
    fn parse_body(body: &str) -> Result<Vec<String>, Vec<String>> {
        let source = format!("fn f() {{\n{body}\n}}");
        let mut lexer = Lexer::new(&source);
        let tokens = lexer.tokenize().expect("source should lex");
        match Parser::new(&source, tokens).parse() {
            Ok(program) => match &program.declarations[..] {
                [Declaration::Function { body, .. }] => Ok(body.iter().map(render).collect()),
                other => panic!("expected one function, got {other:?}"),
            },
            Err(errors) => Err(errors.into_iter().map(|e| e.message).collect()),
        }
    }

    fn render(expression: &Expression) -> String {
        match expression {
            Expression::Variable(token) | Expression::Literal(token) => token.value.clone(),
            Expression::Operators(items) => {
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
            Expression::Assignment { lhs, rhs } => format!("{} = {}", render(lhs), render(rhs)),
            Expression::Reference(operand) => format!("&{}", render(operand)),
            Expression::Dereference(operand) => format!("*{}", render(operand)),
            Expression::FieldAccess { base, field } => format!("{}.{}", render(base), field.value),
            Expression::Call { callee, arguments } => {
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

    /// Parses `source` and renders the name of each top-level function.
    fn function_names(source: &str) -> Result<Vec<String>, Vec<String>> {
        let mut lexer = Lexer::new(source);
        let tokens = lexer.tokenize().expect("source should lex");
        match Parser::new(source, tokens).parse() {
            Ok(program) => Ok(program
                .declarations
                .iter()
                .map(|declaration| match declaration {
                    Declaration::Function { name, .. } => name.to_string(),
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
        assert_eq!(errors[0], "expected function name");
    }

    /// Parses `source`, which must fail, and returns `(line, message)` for
    /// each error.
    fn errors(source: &str) -> Vec<(usize, String)> {
        let mut lexer = Lexer::new(source);
        let tokens = lexer.tokenize().expect("source should lex");
        Parser::new(source, tokens)
            .parse()
            .expect_err("source should not parse")
            .into_iter()
            .map(|e| (e.line_number, e.message))
            .collect()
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
        assert_eq!(errors("fn f(a) { a }"), one(1, "expected :"));
        assert_eq!(errors("fn f(a {Int}) { a }"), one(1, "expected :"));
        assert_eq!(
            errors("fn f(mut a: Int) { a }"),
            one(1, "expected parameter name")
        );
        assert_eq!(
            errors("fn f() { entity e = { 1 } }\nfn g() { 1 }"),
            one(1, "expected type declaration")
        );
        // At the top level.
        assert_eq!(
            errors("} } x y\nfn f() { 1 }"),
            one(1, "expected decorator or declaration")
        );
        assert_eq!(errors("+ - x"), one(1, "expected pragma or declaration"));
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
        assert_eq!(errors("fn f() { a +"), one(1, "expected expression"));
        assert_eq!(
            errors("@inline"),
            one(1, "expected decorator or declaration")
        );
    }

    #[test]
    fn later_errors_are_still_reported() {
        assert_eq!(
            errors("fn f() { 1 = 2 }\nfn g(a) { a }\nfn h() { 1 }\n@@1"),
            vec![
                (1, "invalid assignment target".to_owned()),
                (2, "expected :".to_owned()),
                (4, "expected pragma name".to_owned()),
            ]
        );
        // The token an error is on can start the next declaration.
        assert_eq!(
            errors("fn f()\nfn g() { 1 = 2 }"),
            vec![
                (2, "expected {".to_owned()),
                (2, "invalid assignment target".to_owned()),
            ]
        );
    }

    #[test]
    fn list_separators() {
        // `<A + B>`: `+` separated, with no trailing separator.
        let parse = |source: &str, trailing| {
            let mut lexer = Lexer::new(source);
            let tokens = lexer.tokenize().expect("source should lex");
            let mut parser = Parser::new(source, tokens);
            let result = parser.list(
                ">",
                |p| p.check_op("+"),
                trailing,
                |p| p.consume(TokenType::Name, "expected name"),
            );
            match result {
                Ok(items) => Ok(items.iter().map(|t| t.value.clone()).collect()),
                Err(()) => Err(parser
                    .errors
                    .iter()
                    .map(|e| format!("{}: {}", e.column, e.message))
                    .collect::<Vec<_>>()),
            }
        };
        let err = |message: &str| Err(vec![message.to_owned()]);

        for trailing in [Trailing::Allowed, Trailing::Forbidden] {
            assert_eq!(parse("<>", trailing), ok(&[]));
            assert_eq!(parse("<A>", trailing), ok(&["A"]));
            assert_eq!(parse("<A + B>", trailing), ok(&["A", "B"]));
            assert_eq!(parse("<A, B>", trailing), err("3: expected separator or >"));
        }
        assert_eq!(parse("<A + B +>", Trailing::Allowed), ok(&["A", "B"]));
        assert_eq!(
            parse("<A + B +>", Trailing::Forbidden),
            err("8: trailing separator not allowed before >")
        );
    }

    #[test]
    fn separated_items() {
        // The items of `A + B`, and the token left after them.
        let parse = |source: &str| {
            let mut lexer = Lexer::new(source);
            let tokens = lexer.tokenize().expect("source should lex");
            let mut parser = Parser::new(source, tokens);
            let result = parser.separated(
                |p| p.check_op("+"),
                |p| p.consume(TokenType::Name, "expected name"),
            );
            match result {
                Ok(items) => {
                    let items: Vec<&str> = items.iter().map(|t| t.value.as_str()).collect();
                    Ok((items.join(" "), parser.current_token().value.clone()))
                }
                Err(()) => Err(parser
                    .errors
                    .iter()
                    .map(|e| format!("{}: {}", e.column, e.message))
                    .collect::<Vec<_>>()),
            }
        };
        let ok = |items: &str, next: &str| Ok((items.to_owned(), next.to_owned()));
        let err = |message: &str| Err(vec![message.to_owned()]);

        assert_eq!(parse("A"), ok("A", ""));
        assert_eq!(parse("A + B, U"), ok("A B", ","));
        assert_eq!(parse("A + B>"), ok("A B", ">"));
        assert_eq!(parse("A + >"), err("5: expected name"));
        assert_eq!(parse(">"), err("1: expected name"));
    }

    #[test]
    fn operator_errors() {
        let errors = parse_body("a +").unwrap_err();
        assert_eq!(errors[0], "expected expression");

        let errors = parse_body("1 = 2").unwrap_err();
        assert_eq!(errors[0], "invalid assignment target");
    }

    /// Parses `source`, which must be one component declaration, and renders
    /// each field as `name: Type` or `name: Type = default`.
    fn component_fields(source: &str) -> Result<Vec<String>, Vec<String>> {
        let mut lexer = Lexer::new(source);
        let tokens = lexer.tokenize().expect("source should lex");
        match Parser::new(source, tokens).parse() {
            Ok(program) => match &program.declarations[..] {
                [
                    Declaration::Entity {
                        entity:
                            EntityDeclaration::Component {
                                field_declarations, ..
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
        match type_ {
            Type::Entity(name, arguments) if arguments.is_empty() => name.value.clone(),
            Type::Entity(name, arguments) => format!("{}<{}>", name.value, list(arguments)),
            Type::Array(element, length) => format!("[{}; {}]", render_type(element), length.value),
            Type::Slice(element) => format!("[{}]", render_type(element)),
            Type::Tuple(elements) => format!("({})", list(elements)),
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
        assert_eq!(first("entity C { x Int }"), "expected ':'");
        assert_eq!(
            first("entity C { x: Int y: Int }"),
            "expected separator or }"
        );
        assert_eq!(first("entity C { x: Int = }"), "expected expression");
        assert_eq!(first("entity C { x: Int, , }"), "expected field name");
        assert_eq!(first("entity C<T> x: Int"), "expected {");
    }

    /// Parses `source`, which must be one component declaration, and renders
    /// its generics' constraints and its `where` clause.
    fn component_requirements(source: &str) -> Result<Vec<String>, Vec<String>> {
        let mut lexer = Lexer::new(source);
        let tokens = lexer.tokenize().expect("source should lex");
        let render_constraint = |c: &Constraint| {
            if c.arguments.is_empty() {
                c.name.value.clone()
            } else {
                let arguments: Vec<String> = c.arguments.iter().map(render_type).collect();
                format!("{}<{}>", c.name.value, arguments.join(", "))
            }
        };
        match Parser::new(source, tokens).parse() {
            Ok(program) => match &program.declarations[..] {
                [
                    Declaration::Entity {
                        entity:
                            EntityDeclaration::Component {
                                generics,
                                requirements,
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
                    let requirements = requirements.iter().map(|r| match r {
                        Requirement::Function {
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
                        Requirement::Field {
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
                        Requirement::Constraint(c) => render_constraint(c),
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
}
