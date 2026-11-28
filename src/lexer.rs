// Copyright (C) 2025 Devin Rockwell
//
// This file is part of graphene.
//
// graphene is free software: you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 3 of the License, or
// (at your option) any later version.
//
// graphene is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with graphene.  If not, see <https://www.gnu.org/licenses/>.

use unicode_categories::UnicodeCategories;
use unicode_segmentation::UnicodeSegmentation;

use crate::token::{Token, TokenType};

pub struct Lexer<'a> {
    source: &'a str,
    /// The current line, used in error messages.
    line_text: &'a str,
    /// The graphemes of the current line.
    graphemes: Vec<&'a str>,
    /// Index into `graphemes` of the next grapheme to read.
    pos: usize,
    line: usize,
    tokens: Vec<Token>,
    errors: Vec<LexError>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LexError {
    line: String,
    line_number: usize,
    column: usize,
    message: String,
}

impl LexError {
    #[must_use]
    pub fn new(line: String, line_number: usize, column: usize, message: String) -> Self {
        LexError {
            line,
            line_number,
            column,
            message,
        }
    }
}

impl std::fmt::Display for LexError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        writeln!(f, "{} | {}", self.line_number, self.line)?;
        let mut i = 0;
        while i < self.column + 3 {
            write!(f, " ")?;
            i += 1;
        }

        write!(f, "^ {}", self.message)
    }
}

fn is_name_char(c: char) -> bool {
    c.is_alphanumeric() || c.is_mark() || c == '_'
}

fn is_operator_char(c: char) -> bool {
    c.is_symbol() || c.is_punctuation()
}

/// The first `char` of a grapheme, which decides what kind of token it starts.
fn first_char(grapheme: &str) -> char {
    grapheme.chars().next().unwrap_or('\0')
}

impl<'a> Lexer<'a> {
    #[must_use]
    pub fn new(source: &'a str) -> Self {
        Lexer {
            source,
            line_text: "",
            graphemes: Vec::new(),
            pos: 0,
            line: 1,
            tokens: Vec::new(),
            errors: Vec::new(),
        }
    }

    // Cursor helpers. They only look at the current line, and return `None`
    // at its end.

    /// The next grapheme, without consuming it.
    fn peek(&self) -> Option<&'a str> {
        self.graphemes.get(self.pos).copied()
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

    /// The 1-based column of the next grapheme.
    fn column(&self) -> usize {
        self.pos + 1
    }

    /// The 1-based column of the grapheme last consumed.
    fn last_column(&self) -> usize {
        self.pos
    }

    fn error(&mut self, column: usize, message: impl Into<String>) {
        self.errors.push(LexError::new(
            self.line_text.to_owned(),
            self.line,
            column,
            message.into(),
        ));
    }

    fn push(&mut self, token_type: TokenType, value: String, column: usize) {
        self.tokens
            .push(Token::new(token_type, value, self.line, column));
    }

    pub fn tokenize(&mut self) -> Result<&Vec<Token>, &Vec<LexError>> {
        for line_text in self.source.split('\n') {
            self.line_text = line_text;
            self.graphemes = line_text.graphemes(true).collect();
            self.pos = 0;

            loop {
                let column = self.column();
                let Some(grapheme) = self.next() else {
                    break;
                };
                match grapheme {
                    "{" => self.push(TokenType::Lbrace, grapheme.to_owned(), column),
                    "}" => self.push(TokenType::Rbrace, grapheme.to_owned(), column),
                    "(" => self.push(TokenType::Lparen, grapheme.to_owned(), column),
                    ")" => self.push(TokenType::Rparen, grapheme.to_owned(), column),
                    "'" => self.character(column),
                    "\"" => self.string(column),
                    _ => {
                        let c = first_char(grapheme);
                        if c.is_ascii_digit() {
                            self.number(grapheme, column);
                        } else if c.is_whitespace() {
                        } else if is_name_char(c) {
                            self.name_or_keyword(grapheme, column);
                        } else if is_operator_char(c) {
                            self.operator(grapheme, column);
                        } else {
                            self.error(column, format!("Unexpected character: {grapheme}"));
                        }
                    }
                }
            }

            self.line += 1;
        }

        if self.errors.is_empty() {
            self.tokens.push(Token::new(
                TokenType::EOF,
                "".to_owned(),
                self.line - 1,
                self.column(),
            ));
            Ok(&self.tokens)
        } else {
            Err(&self.errors)
        }
    }

    /// A number literal; `first` is its first digit, already consumed.
    fn number(&mut self, first: &str, column: usize) {
        let mut is_float = false;
        let mut is_scientific = false;
        let mut number = first.to_owned();
        while let Some(grapheme) = self.peek() {
            if first_char(grapheme).is_ascii_digit() {
                number.push_str(grapheme);
                self.next();
            } else if grapheme == "." {
                if is_float {
                    self.error(
                        self.column(),
                        "number may not contain multiple fractional parts",
                    );
                    return;
                }
                is_float = true;
                number.push_str(grapheme);
                self.next();
                if !self.peek_is(|c| c.is_ascii_digit()) {
                    self.error(self.last_column(), "expected at least one digit after '.'");
                    return;
                }
            } else if grapheme == "_" {
                self.next();
            } else if grapheme == "e" || grapheme == "E" {
                if is_scientific {
                    self.error(
                        self.column(),
                        "number may not contain multiple exponential parts",
                    );
                    return;
                }
                is_float = true;
                is_scientific = true;
                number.push_str(grapheme);
                self.next();
                if self.peek().is_none() {
                    self.error(self.last_column(), "expected at least one digit after 'e'");
                    return;
                }
                if let Some(sign) = self.next_if(|c| c == '+' || c == '-') {
                    number.push_str(sign);
                }
                if let Some(digit) = self.next_if(|c| c.is_ascii_digit()) {
                    number.push_str(digit);
                } else {
                    self.error(
                        self.last_column(),
                        "expected at least one digit in exponent",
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
        self.push(token_type, number, column);
    }

    /// A name or keyword; `first` is its first grapheme, already consumed.
    fn name_or_keyword(&mut self, first: &str, column: usize) {
        let mut name = first.to_owned();
        while let Some(grapheme) = self.next_if(is_name_char) {
            name.push_str(grapheme);
        }

        let token_type = match name.as_str() {
            "const" => TokenType::Const,
            "entity" => TokenType::Entity,
            "noinit" => TokenType::NoInit,
            "enum" => TokenType::Enum,
            "system" => TokenType::System,
            "fn" => TokenType::Fn,
            "extern" => TokenType::Extern,
            "decorator" => TokenType::Decorator,
            "macro" => TokenType::Macro,
            "for" => TokenType::For,
            "in" => TokenType::In,
            "break" => TokenType::Break,
            "continue" => TokenType::Continue,
            "while" => TokenType::While,
            "match" => TokenType::Match,
            "if" => TokenType::If,
            "else" => TokenType::Else,
            "elseif" => TokenType::ElseIf,
            "true" => TokenType::True,
            "false" => TokenType::False,
            "null" => TokenType::Null,
            "dyn" => TokenType::Dyn,
            "mut" => TokenType::Mut,
            _ => TokenType::Name,
        };

        self.push(token_type, name, column);
    }

    /// Operators are always a single grapheme. Multi-grapheme operators
    /// (`==`, `<<`, `->`, ...) are assembled by the parser from adjacent tokens.
    fn operator(&mut self, operator: &str, column: usize) {
        if operator == "/" && self.peek() == Some("/") {
            // A comment runs to the end of the line.
            self.pos = self.graphemes.len();
            return;
        }

        let token_type = match operator {
            "=" => TokenType::Equal,
            ":" => TokenType::Colon,
            "," => TokenType::Comma,
            "." => TokenType::Dot,
            "@" => TokenType::At,
            _ => TokenType::Operator,
        };

        self.push(token_type, operator.to_owned(), column);
    }

    /// A character literal; the opening `'` at `column` is already consumed.
    fn character(&mut self, column: usize) {
        if self.peek().is_none() {
            self.error(self.last_column(), "expected character after '");
        }
        let mut char_value = String::with_capacity(1);
        let mut char_len = 0;
        while let Some(grapheme) = self.peek() {
            if grapheme == "\\" {
                let escape_column = self.column();
                self.next();
                let Some(escape) = self.next() else {
                    self.error(escape_column, "expected character after '\\'");
                    return;
                };
                match escape {
                    "a" => char_value.push('\x07'),
                    "b" => char_value.push('\x08'),
                    "f" => char_value.push('\x0C'),
                    "n" => char_value.push('\n'),
                    "r" => char_value.push('\r'),
                    "t" => char_value.push('\t'),
                    "v" => char_value.push('\x0B'),
                    "\\" => char_value.push('\\'),
                    "\"" => char_value.push('"'),
                    "'" => char_value.push('\''),
                    "0" => char_value.push('\0'),
                    "u" | "U" => {
                        let mut digits = String::with_capacity(6);
                        while digits.len() < 6 {
                            let Some(digit) = self.next_if(|c| c.is_ascii_hexdigit()) else {
                                break;
                            };
                            digits.push_str(digit);
                        }
                        if digits.len() != 4 && digits.len() != 6 {
                            self.error(self.last_column(), "expected 4 or 6 hex digits after \\u");
                            return;
                        }
                        let codepoint = u32::from_str_radix(&digits, 16).unwrap_or(0);
                        char_value.push(char::from_u32(codepoint).unwrap_or('\0'));
                    }
                    _ => {
                        self.error(
                            escape_column,
                            format!("invalid escape sequence: \\{escape}"),
                        );
                        return;
                    }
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
            self.error(self.last_column(), "unterminated character literal");
            return;
        }

        if char_len != 1 {
            self.error(
                self.last_column(),
                "character literal must consist of a single character or escape sequence",
            );
        }

        self.next(); // consume the closing '

        self.push(TokenType::Char, char_value, column);
    }

    /// A string literal; the opening `"` at `column` is already consumed.
    fn string(&mut self, column: usize) {
        let mut string_value = String::with_capacity(16);
        while let Some(grapheme) = self.peek() {
            if grapheme == "\\" {
                let escape_column = self.column();
                self.next();
                let Some(escape) = self.next() else {
                    self.error(escape_column, "expected character after '\\'");
                    return;
                };
                match escape {
                    "a" => string_value.push('\x07'),
                    "b" => string_value.push('\x08'),
                    "f" => string_value.push('\x0C'),
                    "n" => string_value.push('\n'),
                    "r" => string_value.push('\r'),
                    "t" => string_value.push('\t'),
                    "v" => string_value.push('\x0B'),
                    "\\" => string_value.push('\\'),
                    "\"" => string_value.push('"'),
                    "'" => string_value.push('\''),
                    "0" => string_value.push('\0'),
                    "u" | "U" => {
                        let mut digits = String::with_capacity(6);
                        while digits.len() < 6 {
                            let Some(digit) = self.next_if(|c| c.is_ascii_hexdigit()) else {
                                break;
                            };
                            digits.push_str(digit);
                        }
                        if digits.len() != 4 && digits.len() != 6 {
                            self.error(self.last_column(), "expected 4 or 6 hex digits after \\u");
                            return;
                        }
                        let codepoint = u32::from_str_radix(&digits, 16).unwrap_or(0);
                        string_value.push(char::from_u32(codepoint).unwrap_or('\0'));
                    }
                    _ => {
                        self.error(
                            escape_column,
                            format!("invalid escape sequence: \\{escape}"),
                        );
                        return;
                    }
                }
            } else if grapheme == "\"" {
                break;
            } else {
                string_value.push_str(grapheme);
                self.next();
            }
        }

        if self.peek() != Some("\"") {
            self.error(self.last_column(), "unterminated string literal");
        }

        self.next(); // consume the closing "

        self.push(TokenType::String, string_value, column);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::token::TokenType;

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
            Token::new(TokenType::Const, "const".to_owned(), 2, 1),
            Token::new(TokenType::Name, "x".to_owned(), 2, 7),
            Token::new(TokenType::Equal, "=".to_owned(), 2, 9),
            Token::new(TokenType::Integer, "5".to_owned(), 2, 11),
            Token::new(TokenType::Const, "const".to_owned(), 3, 1),
            Token::new(TokenType::Name, "y".to_owned(), 3, 7),
            Token::new(TokenType::Equal, "=".to_owned(), 3, 9),
            Token::new(TokenType::Float, "3.14".to_owned(), 3, 11),
            Token::new(TokenType::Const, "const".to_owned(), 4, 1),
            Token::new(TokenType::Name, "z".to_owned(), 4, 7),
            Token::new(TokenType::Equal, "=".to_owned(), 4, 9),
            Token::new(TokenType::Float, "1e10".to_owned(), 4, 11),
            Token::new(TokenType::Float, "1.0".to_owned(), 5, 1),
            Token::new(TokenType::String, "hello world".to_owned(), 6, 1),
            Token::new(TokenType::String, "\u{7}\05á\u{01F600}®".to_owned(), 7, 1),
            Token::new(TokenType::Char, "a".to_owned(), 8, 1),
            Token::new(TokenType::Char, "≈".to_owned(), 9, 1),
            Token::new(TokenType::Equal, "=".to_owned(), 10, 1),
            Token::new(TokenType::Operator, "-".to_owned(), 11, 1),
            Token::new(TokenType::Operator, "-".to_owned(), 11, 2),
            Token::new(TokenType::Lbrace, "{".to_owned(), 13, 1),
            Token::new(TokenType::Rbrace, "}".to_owned(), 13, 2),
            Token::new(TokenType::Lparen, "(".to_owned(), 14, 1),
            Token::new(TokenType::Rparen, ")".to_owned(), 14, 2),
            Token::new(TokenType::EOF, "".to_owned(), 15, 1),
        ];
        let mut lexer = Lexer::new(source);
        let result = lexer.tokenize();
        assert!(result.is_ok());
        assert_eq!(result.unwrap(), &expected_output);
    }

    #[test]
    fn test_lexer_exponent_at_end_of_line() {
        let source = "1e5\n2e+5\n3E-5";
        let expected_output = vec![
            Token::new(TokenType::Float, "1e5".to_owned(), 1, 1),
            Token::new(TokenType::Float, "2e+5".to_owned(), 2, 1),
            Token::new(TokenType::Float, "3E-5".to_owned(), 3, 1),
            Token::new(TokenType::EOF, "".to_owned(), 3, 5),
        ];
        let mut lexer = Lexer::new(source);
        assert_eq!(lexer.tokenize(), Ok(&expected_output));
    }
}
