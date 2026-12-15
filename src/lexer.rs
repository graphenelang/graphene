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
use bumpalo::collections::Vec as BumpVec;
use unicode_categories::UnicodeCategories;
use unicode_segmentation::UnicodeSegmentation;

use crate::{
    diagnostic::{Diagnostic, codes},
    source::{SourceFile, Span},
    symbol::{Symbol, sym},
    token::{Token, TokenType},
};

pub struct Lexer<'a> {
    file: &'a SourceFile,
    /// The graphemes of the file, each with its byte offset in the file's
    /// text.
    graphemes: Vec<(usize, &'a str)>,
    /// Index into `graphemes` of the next grapheme to read.
    pos: usize,
    /// Built in the arena, so they outlive the lexer.
    tokens: BumpVec<'a, Token>,
    errors: Vec<Diagnostic>,
}

fn is_name_char(c: char) -> bool {
    c.is_alphanumeric() || c.is_mark() || c == '_'
}

fn is_operator_char(c: char) -> bool {
    c.is_symbol() || c.is_punctuation()
}

const UNTERMINATED_STRING: &str = "unterminated string literal";
const UNTERMINATED_CHARACTER: &str = "unterminated character literal";

/// True if `diagnostic` reports a string literal that reached the end of
/// the file without its closing `"`. More text could still close it, so the
/// REPL waits for more lines. It is always the last diagnostic, since the
/// string takes in the rest of the file.
#[must_use]
pub fn is_unterminated_string(diagnostic: &Diagnostic) -> bool {
    diagnostic.code == Some(codes::UNTERMINATED_LITERAL)
        && diagnostic.message == UNTERMINATED_STRING
}

/// True if `grapheme` ends a line. A `\r\n` pair is a single grapheme.
fn is_line_break(grapheme: &str) -> bool {
    grapheme == "\n" || grapheme == "\r\n"
}

/// The first `char` of a grapheme, which decides what kind of token it starts.
fn first_char(grapheme: &str) -> char {
    grapheme.chars().next().unwrap_or('\0')
}

impl<'a> Lexer<'a> {
    /// A lexer over `file`, which puts its tokens in `arena`. Token spans are
    /// offsets in the file's source map.
    #[must_use]
    pub fn new(file: &'a SourceFile, arena: &'a Bump) -> Self {
        Lexer {
            file,
            graphemes: file.text().grapheme_indices(true).collect(),
            pos: 0,
            tokens: BumpVec::new_in(arena),
            errors: Vec::new(),
        }
    }

    // Cursor helpers. They return `None` at the end of the file.

    /// The next grapheme, without consuming it.
    fn peek(&self) -> Option<&'a str> {
        self.peek_nth(0)
    }

    /// The grapheme `n` places past the next one, without consuming anything.
    fn peek_nth(&self, n: usize) -> Option<&'a str> {
        self.graphemes
            .get(self.pos + n)
            .map(|&(_, grapheme)| grapheme)
    }

    /// Consumes and returns the next grapheme.
    fn next(&mut self) -> Option<&'a str> {
        let grapheme = self.peek()?;
        self.pos += 1;
        Some(grapheme)
    }

    /// Consumes and returns the next grapheme if its first char matches `pred`.
    fn next_if(&mut self, pred: impl Fn(char) -> bool) -> Option<&'a str> {
        let grapheme = self.peek().filter(|g| pred(first_char(g)))?;
        self.pos += 1;
        Some(grapheme)
    }

    /// True if the next grapheme's first char matches `pred`.
    fn peek_is(&self, pred: impl Fn(char) -> bool) -> bool {
        self.peek().is_some_and(|g| pred(first_char(g)))
    }

    /// True if the next grapheme is a line break, or there is none.
    fn at_line_end(&self) -> bool {
        self.peek().is_none_or(is_line_break)
    }

    /// The offset of the grapheme at index `index`, or of the file's end if
    /// there's no such grapheme.
    fn offset_of(&self, index: usize) -> usize {
        self.graphemes
            .get(index)
            .map_or(self.file.end(), |&(offset, _)| self.file.start() + offset)
    }

    /// The offset of the next grapheme, which is also the end of the last one
    /// consumed.
    fn here(&self) -> usize {
        self.offset_of(self.pos)
    }

    /// The span of the grapheme last consumed.
    fn last(&self) -> Span {
        Span::new(self.offset_of(self.pos.saturating_sub(1)), self.here())
    }

    /// The span of the next grapheme, empty at the end of the line.
    fn next_span(&self) -> Span {
        Span::new(self.here(), self.offset_of(self.pos + 1))
    }

    /// Records an error pointing at `span`.
    fn error(&mut self, span: Span, message: impl Into<String>) {
        self.emit(Diagnostic::error(message).at(span));
    }

    /// Records `diagnostic`.
    fn emit(&mut self, diagnostic: Diagnostic) {
        self.errors.push(diagnostic);
    }

    /// The span from `start` to the next grapheme.
    fn since(&self, start: usize) -> Span {
        Span::new(start, self.here())
    }

    /// A malformed-number error at `span`, with the number so far, from
    /// `start`, as a secondary label.
    fn number_error(&mut self, start: usize, span: Span, message: &str, label: &str) {
        let so_far = Span::new(start, span.start);
        self.emit(
            Diagnostic::error(message)
                .code(codes::MALFORMED_NUMBER)
                .primary(span, label)
                .secondary(so_far, "in this number"),
        );
    }

    /// An unterminated character literal, which opened at `start` and
    /// reached the end of its line.
    fn unterminated_character(&mut self, start: usize) {
        self.emit(
            Diagnostic::error(UNTERMINATED_CHARACTER)
                .code(codes::UNTERMINATED_LITERAL)
                .primary(Span::empty_at(self.here()), "expected `'`")
                .secondary(Span::new(start, start + 1), "character starts here")
                .note("character literals can't span lines"),
        );
    }

    /// An unterminated string literal, which opened at `start` and reached
    /// the end of the file. The error points at the opening quote, since the
    /// end of the file may be far from the mistake.
    fn unterminated_string(&mut self, start: usize) {
        self.emit(
            Diagnostic::error(UNTERMINATED_STRING)
                .code(codes::UNTERMINATED_LITERAL)
                .primary(Span::new(start, start + 1), "this string is never closed")
                .secondary(
                    Span::empty_at(self.here()),
                    "the file ends here, without a closing `\"`",
                ),
        );
    }

    /// Adds a token that starts at `start` and ends at the next grapheme.
    fn push(&mut self, token_type: TokenType, value: Symbol, start: usize) {
        self.tokens
            .push(Token::new(token_type, value, Span::new(start, self.here())));
    }

    /// Splits the source into tokens, ending with an `EOF` token. The tokens
    /// live in the arena.
    ///
    /// # Errors
    ///
    /// Returns every diagnostic found, such as an unterminated string or an
    /// unknown escape, if there were any.
    pub fn tokenize(mut self) -> Result<&'a [Token], Vec<Diagnostic>> {
        loop {
            let start = self.here();
            let Some(grapheme) = self.next() else {
                break;
            };
            match grapheme {
                "{" => self.push(TokenType::Lbrace, sym::LBRACE, start),
                "}" => self.push(TokenType::Rbrace, sym::RBRACE, start),
                "(" => self.push(TokenType::Lparen, sym::LPAREN, start),
                ")" => self.push(TokenType::Rparen, sym::RPAREN, start),
                "'" => self.character(start),
                "\"" => self.string(start),
                _ => {
                    // Line breaks are whitespace: `\n` and the `\r` of `\r\n`.
                    let c = first_char(grapheme);
                    if c.is_ascii_digit() {
                        self.number(grapheme, start);
                    } else if c.is_whitespace() {
                    } else if is_name_char(c) {
                        self.name_or_keyword(grapheme, start);
                    } else if is_operator_char(c) {
                        self.operator(grapheme, start);
                    } else {
                        // Show the code points, since the character may be
                        // invisible.
                        let code_points: Vec<String> = grapheme
                            .chars()
                            .map(|c| format!("U+{:04X}", u32::from(c)))
                            .collect();
                        self.emit(
                            Diagnostic::error(format!(
                                "unexpected character `{grapheme}` ({})",
                                code_points.join(" ")
                            ))
                            .primary(self.last(), "not valid here"),
                        );
                    }
                }
            }
        }

        if self.errors.is_empty() {
            self.tokens.push(Token::new(
                TokenType::EOF,
                sym::EMPTY,
                Span::empty_at(self.file.end()),
            ));
            Ok(self.tokens.into_bump_slice())
        } else {
            Err(self.errors)
        }
    }

    /// A number literal; `first` is its first digit, already consumed.
    fn number(&mut self, first: &str, start: usize) {
        let mut is_float = false;
        let mut is_scientific = false;
        let mut number = first.to_owned();
        while let Some(grapheme) = self.peek() {
            if first_char(grapheme).is_ascii_digit() {
                number.push_str(grapheme);
                self.next();
            } else if grapheme == "." {
                if is_float {
                    let message = if is_scientific {
                        "a number's fractional part must come before its exponent"
                    } else {
                        "a number can't have two fractional parts"
                    };
                    self.number_error(start, self.next_span(), message, "unexpected `.`");
                    return;
                }
                is_float = true;
                number.push_str(grapheme);
                self.next();
                if !self.peek_is(|c| c.is_ascii_digit()) {
                    let dot = self.last();
                    self.emit(
                        Diagnostic::error("expected a digit after `.`")
                            .code(codes::MALFORMED_NUMBER)
                            .primary(dot, "a fractional part needs a digit")
                            .secondary(Span::new(start, dot.start), "in this number")
                            .suggest("add a zero", Span::empty_at(dot.end), "0"),
                    );
                    return;
                }
            } else if grapheme == "_" {
                self.next();
            } else if grapheme == "e" || grapheme == "E" {
                if is_scientific {
                    self.number_error(
                        start,
                        self.next_span(),
                        "a number can't have two exponents",
                        "second exponent",
                    );
                    return;
                }
                is_float = true;
                is_scientific = true;
                let exponent_start = self.here();
                number.push_str(grapheme);
                self.next();
                if let Some(sign) = self.next_if(|c| c == '+' || c == '-') {
                    number.push_str(sign);
                }
                if let Some(digit) = self.next_if(|c| c.is_ascii_digit()) {
                    number.push_str(digit);
                } else {
                    self.number_error(
                        start,
                        self.since(exponent_start),
                        "expected a digit in the exponent",
                        "an exponent needs a digit",
                    );
                    return;
                }
            } else {
                break;
            }
        }
        let token_type = if is_float {
            TokenType::Float
        } else {
            TokenType::Integer
        };
        self.push(token_type, Symbol::intern(&number), start);
    }

    /// A name or keyword; `first` is its first grapheme, already consumed.
    fn name_or_keyword(&mut self, first: &str, start: usize) {
        let mut name = first.to_owned();
        while let Some(grapheme) = self.next_if(is_name_char) {
            name.push_str(grapheme);
        }

        let name = Symbol::intern(&name);
        let token_type = match name {
            sym::CONST => TokenType::Const,
            sym::ENTITY => TokenType::Entity,
            sym::ENUM => TokenType::Enum,
            sym::SYSTEM => TokenType::System,
            sym::FN => TokenType::Fn,
            sym::EXTERN => TokenType::Extern,
            sym::DECORATOR => TokenType::Decorator,
            sym::MACRO => TokenType::Macro,
            sym::FOR => TokenType::For,
            sym::IN => TokenType::In,
            sym::BREAK => TokenType::Break,
            sym::CONTINUE => TokenType::Continue,
            sym::CONSTRAINT => TokenType::Constraint,
            sym::WHERE => TokenType::Where,
            sym::WHILE => TokenType::While,
            sym::MATCH => TokenType::Match,
            sym::IF => TokenType::If,
            sym::ELSE => TokenType::Else,
            sym::ELSEIF => TokenType::ElseIf,
            sym::TRUE => TokenType::True,
            sym::FALSE => TokenType::False,
            sym::NULL => TokenType::Null,
            sym::DYN => TokenType::Dyn,
            sym::MUT => TokenType::Mut,
            _ => TokenType::Name,
        };

        self.push(token_type, name, start);
    }

    /// Operators are always a single grapheme. Multi-grapheme operators
    /// (`==`, `<<`, `->`, ...) are assembled by the parser from adjacent tokens.
    fn operator(&mut self, operator: &str, start: usize) {
        if operator == "/" && self.peek() == Some("/") {
            // A comment runs to the end of the line.
            while !self.at_line_end() {
                self.next();
            }
            return;
        }

        let operator = Symbol::intern(operator);
        let token_type = match operator {
            sym::EQUAL => TokenType::Equal,
            sym::COLON => TokenType::Colon,
            sym::COMMA => TokenType::Comma,
            sym::DOT => TokenType::Dot,
            sym::AT => TokenType::At,
            _ => TokenType::Operator,
        };

        self.push(token_type, operator, start);
    }

    /// An escape sequence starting at the next grapheme, a `\\`. Returns
    /// `None` after reporting an error if it is invalid.
    fn escape(&mut self) -> Option<char> {
        let backslash = self.next_span();
        self.next(); // consume the backslash
        let Some(escape) = self.peek().filter(|&g| !is_line_break(g)) else {
            self.error(backslash, "expected a character after `\\`");
            return None;
        };
        self.next();
        let c = match escape {
            "a" => '\x07',
            "b" => '\x08',
            "f" => '\x0C',
            "n" => '\n',
            "r" => '\r',
            "t" => '\t',
            "v" => '\x0B',
            "\\" => '\\',
            "\"" => '"',
            "'" => '\'',
            "0" => '\0',
            "u" | "U" => {
                let mut digits = String::with_capacity(6);
                while digits.len() < 6 {
                    let Some(digit) = self.next_if(|c| c.is_ascii_hexdigit()) else {
                        break;
                    };
                    digits.push_str(digit);
                }
                let whole = self.since(backslash.start);
                if digits.len() != 4 && digits.len() != 6 {
                    self.emit(
                        Diagnostic::error(format!(
                            "`\\{escape}` needs 4 or 6 hex digits, found {}",
                            digits.len()
                        ))
                        .code(codes::INVALID_UNICODE_ESCAPE)
                        .primary(whole, "in this escape")
                        .help("pad the code point with leading zeros, as in `\\u0041`"),
                    );
                    return None;
                }
                // Fails for surrogates and values above 0x10FFFF. Parsing
                // can also fail if a digit carries a combining mark.
                let c = u32::from_str_radix(&digits, 16)
                    .ok()
                    .and_then(char::from_u32);
                let Some(c) = c else {
                    self.emit(
                        Diagnostic::error(format!(
                            "`\\{escape}{digits}` is not a valid Unicode character"
                        ))
                        .code(codes::INVALID_UNICODE_ESCAPE)
                        .primary(whole, "not a Unicode scalar value")
                        .note("a code point must be 0 to D7FF or E000 to 10FFFF (hex)"),
                    );
                    return None;
                };
                c
            }
            _ => {
                self.emit(
                    Diagnostic::error(format!("unknown escape sequence `\\{escape}`"))
                        .code(codes::UNKNOWN_ESCAPE)
                        .primary(self.since(backslash.start), "unknown escape")
                        .help(
                            "the escapes are `\\a` `\\b` `\\f` `\\n` `\\r` `\\t` `\\v` \
                             `\\\\` `\\\"` `\\'` `\\0`, and `\\u` with 4 or 6 hex digits",
                        )
                        .suggest("to write a backslash, double it", backslash, "\\\\"),
                );
                return None;
            }
        };
        Some(c)
    }

    /// A character literal; the opening `'` at `start` is already consumed.
    fn character(&mut self, start: usize) {
        if self.at_line_end() {
            self.unterminated_character(start);
            return;
        }
        let mut char_value = String::with_capacity(1);
        let mut char_len = 0;
        while let Some(grapheme) = self.peek().filter(|&g| !is_line_break(g)) {
            if grapheme == "\\" {
                match self.escape() {
                    Some(c) => char_value.push(c),
                    // Already reported; at the end of the line there is no
                    // closing ' to find.
                    None if self.at_line_end() => return,
                    // Already reported; keep going to the closing '.
                    None => {}
                }
                char_len += 1;
            } else if grapheme == "'" {
                break;
            } else {
                char_value.push_str(grapheme);
                self.next();
                char_len += grapheme.chars().count();
            }
        }

        if self.peek() != Some("'") {
            self.unterminated_character(start);
            return;
        }

        self.next(); // consume the closing '

        if char_len != 1 {
            self.emit(
                Diagnostic::error("a character literal must hold exactly one character")
                    .primary(
                        self.since(start),
                        format!("this holds {char_len} characters"),
                    )
                    .help("for text, use a string literal in double quotes"),
            );
        }

        self.push(TokenType::Char, Symbol::intern(&char_value), start);
    }

    /// A string literal; the opening `"` at `start` is already consumed.
    ///
    /// A string may span lines, and its line breaks are part of its value.
    /// As in Rust, a `\` just before a line break joins the lines: the break
    /// and the whitespace after it are skipped.
    fn string(&mut self, start: usize) {
        let mut string_value = String::with_capacity(16);
        while let Some(grapheme) = self.peek() {
            match grapheme {
                "\"" => break,
                // At the end of the file, more text could still follow the
                // `\`, so the string is only unterminated.
                "\\" if self.peek_nth(1).is_none_or(is_line_break) => {
                    self.next(); // the backslash
                    while self.next_if(char::is_whitespace).is_some() {}
                }
                "\\" => {
                    // An invalid escape is already reported; keep going to
                    // the closing ".
                    if let Some(c) = self.escape() {
                        string_value.push(c);
                    }
                }
                _ => {
                    // The value doesn't depend on the file's line endings.
                    if grapheme == "\r\n" {
                        string_value.push('\n');
                    } else {
                        string_value.push_str(grapheme);
                    }
                    self.next();
                }
            }
        }

        if self.peek() != Some("\"") {
            self.unterminated_string(start);
            return;
        }

        self.next(); // consume the closing "

        self.push(TokenType::String, Symbol::intern(&string_value), start);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::source::SourceMap;
    use crate::token::TokenType;

    /// A token as `(type, value, line, column)`, where the line and column
    /// are where it starts.
    type Located = (TokenType, String, usize, usize);

    /// Lexes `source`, which must lex, and locates each token.
    fn lex(source: &str) -> Vec<Located> {
        let mut map = SourceMap::new();
        let id = map.add_file("test", source);
        let file = &map[id];
        let arena = Bump::new();
        let tokens = Lexer::new(file, &arena)
            .tokenize()
            .expect("source should lex");
        tokens
            .iter()
            .map(|token| {
                let at = file.location(token.span.start);
                (
                    token.token_type,
                    token.value.to_string(),
                    at.line,
                    at.column,
                )
            })
            .collect()
    }

    fn token(token_type: TokenType, value: &str, line: usize, column: usize) -> Located {
        (token_type, value.to_owned(), line, column)
    }

    #[test]
    fn token_spans_cover_their_text() {
        let mut map = SourceMap::new();
        let id = map.add_file("test", "x = \"a\\n\" 1.5e3 漢字");
        let file = &map[id];
        let arena = Bump::new();
        let tokens = Lexer::new(file, &arena)
            .tokenize()
            .expect("source should lex");
        let texts: Vec<&str> = tokens
            .iter()
            .map(|token| file.slice(token.span).expect("span should be in the file"))
            .collect();
        assert_eq!(texts, ["x", "=", "\"a\\n\"", "1.5e3", "漢字", ""]);
    }

    #[test]
    fn test_lexer_correct_input() {
        let source = r#"
const x = 5
const y = 3.14
const z = 1e10
1.0
"hello world"
"\a\05á\U01F600®"
'a'
'≈'
=
--
// this is a comment
{}
()
"#;

        let expected_output = vec![
            token(TokenType::Const, "const", 2, 1),
            token(TokenType::Name, "x", 2, 7),
            token(TokenType::Equal, "=", 2, 9),
            token(TokenType::Integer, "5", 2, 11),
            token(TokenType::Const, "const", 3, 1),
            token(TokenType::Name, "y", 3, 7),
            token(TokenType::Equal, "=", 3, 9),
            token(TokenType::Float, "3.14", 3, 11),
            token(TokenType::Const, "const", 4, 1),
            token(TokenType::Name, "z", 4, 7),
            token(TokenType::Equal, "=", 4, 9),
            token(TokenType::Float, "1e10", 4, 11),
            token(TokenType::Float, "1.0", 5, 1),
            token(TokenType::String, "hello world", 6, 1),
            token(TokenType::String, "\u{7}\u{0}5á\u{01F600}®", 7, 1),
            token(TokenType::Char, "a", 8, 1),
            token(TokenType::Char, "≈", 9, 1),
            token(TokenType::Equal, "=", 10, 1),
            token(TokenType::Operator, "-", 11, 1),
            token(TokenType::Operator, "-", 11, 2),
            token(TokenType::Lbrace, "{", 13, 1),
            token(TokenType::Rbrace, "}", 13, 2),
            token(TokenType::Lparen, "(", 14, 1),
            token(TokenType::Rparen, ")", 14, 2),
            token(TokenType::EOF, "", 15, 1),
        ];
        assert_eq!(lex(source), expected_output);
    }

    /// Lexes `source`, which must fail, and returns `(column, message)` for
    /// each error.
    fn errors(source: &str) -> Vec<(usize, String)> {
        let mut map = SourceMap::new();
        let id = map.add_file("test", source);
        let file = &map[id];
        let arena = Bump::new();
        let errors = Lexer::new(file, &arena)
            .tokenize()
            .expect_err("source should not lex");
        errors
            .iter()
            .map(|e| {
                let span = e.primary_span().expect("lexer errors point somewhere");
                (file.location(span.start).column, e.message.clone())
            })
            .collect()
    }

    #[test]
    fn test_lexer_invalid_unicode_escape() {
        let message = |s: &str| format!("`{s}` is not a valid Unicode character");
        // A surrogate, and a value above 0x10FFFF.
        assert_eq!(errors(r#""\uD800""#), vec![(2, message(r"\uD800"))]);
        assert_eq!(errors(r"'\U110000'")[0], (2, message(r"\U110000")));
    }

    #[test]
    fn test_lexer_bad_escape_reported_once() {
        let invalid = |column| vec![(column, r"unknown escape sequence `\q`".to_owned())];
        assert_eq!(errors(r"c = '\q'"), invalid(6));
        assert_eq!(errors(r#"s = "a\qb""#), invalid(7));
        assert_eq!(
            errors(r#"s = "\q"#),
            vec![
                (6, r"unknown escape sequence `\q`".to_owned()),
                (5, "unterminated string literal".to_owned()),
            ]
        );
    }

    #[test]
    fn test_lexer_quote_at_end_of_line() {
        // The error points just past the quote, where the closing one should
        // be.
        assert_eq!(
            errors("c = '"),
            vec![(6, "unterminated character literal".to_owned())]
        );
    }

    #[test]
    fn crlf_line_breaks_are_whitespace() {
        let expected_output = vec![
            token(TokenType::Name, "x", 1, 1),
            token(TokenType::String, "a", 2, 1),
            token(TokenType::EOF, "", 3, 1),
        ];
        assert_eq!(lex("x // comment\r\n\"a\"\r\n"), expected_output);
    }

    #[test]
    fn characters_stop_at_a_line_break() {
        // The quote on the next line doesn't close the literal; it opens
        // another.
        let unterminated = "unterminated character literal".to_owned();
        assert_eq!(
            errors("c = 'a\n'"),
            vec![(7, unterminated.clone()), (2, unterminated)]
        );
        assert_eq!(
            errors("c = '\\\nx"),
            vec![(6, r"expected a character after `\`".to_owned())]
        );
    }

    #[test]
    fn strings_span_lines() {
        let expected_output = vec![
            token(TokenType::Name, "s", 1, 1),
            token(TokenType::Equal, "=", 1, 3),
            token(TokenType::String, "a\n  b", 1, 5),
            token(TokenType::Name, "x", 3, 1),
            token(TokenType::EOF, "", 3, 2),
        ];
        assert_eq!(lex("s = \"a\n  b\"\nx"), expected_output);

        // The token's span covers every line of the string.
        let mut map = SourceMap::new();
        let id = map.add_file("test", "\"a\nb\" x");
        let file = &map[id];
        let arena = Bump::new();
        let tokens = Lexer::new(file, &arena)
            .tokenize()
            .expect("source should lex");
        assert_eq!(file.slice(tokens[0].span), Some("\"a\nb\""));
    }

    #[test]
    fn crlf_in_a_string_is_lf() {
        assert_eq!(lex("\"a\r\nb\"")[0].1, "a\nb");
    }

    #[test]
    fn backslash_joins_lines_in_a_string() {
        let value = |source| lex(source)[0].1.clone();
        assert_eq!(value("\"one \\\n    two\""), "one two");
        assert_eq!(value("\"one \\\r\n\ttwo\""), "one two");
        // All the whitespace is skipped, including blank lines.
        assert_eq!(value("\"a\\\n\n  b\""), "ab");
        // Line breaks without a backslash stay.
        assert_eq!(value("\"a\\\n  b\n  c\""), "ab\n  c");
    }

    #[test]
    fn unterminated_strings_reach_the_end_of_the_file() {
        // The error points at the opening quote.
        let unterminated = vec![(5, "unterminated string literal".to_owned())];
        assert_eq!(errors("s = \"a\nb"), unterminated);
        assert_eq!(errors(r#"s = "a\"#), unterminated);
    }

    #[test]
    fn quotes_in_comments_are_ignored() {
        let expected_output = vec![
            token(TokenType::Name, "x", 2, 1),
            token(TokenType::EOF, "", 2, 2),
        ];
        assert_eq!(lex("// \"\nx"), expected_output);
    }

    #[test]
    fn test_lexer_exponent_at_end_of_line() {
        let expected_output = vec![
            token(TokenType::Float, "1e5", 1, 1),
            token(TokenType::Float, "2e+5", 2, 1),
            token(TokenType::Float, "3E-5", 3, 1),
            token(TokenType::EOF, "", 3, 5),
        ];
        assert_eq!(lex("1e5\n2e+5\n3E-5"), expected_output);
    }
}
