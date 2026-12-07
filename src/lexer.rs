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

use unicode_categories::UnicodeCategories;
use unicode_segmentation::UnicodeSegmentation;

use crate::{
    diagnostic::Diagnostic,
    token::{Token, TokenType},
};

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
    errors: Vec<Diagnostic>,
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
        self.errors
            .push(Diagnostic::new(message, self.line_text, self.line, column));
    }

    fn push(&mut self, token_type: TokenType, value: String, column: usize) {
        self.tokens
            .push(Token::new(token_type, value, self.line, column));
    }

    /// Splits the source into tokens, ending with an `EOF` token.
    ///
    /// # Errors
    ///
    /// Returns every diagnostic found, such as an unterminated string or an
    /// unknown escape, if there were any.
    pub fn tokenize(&mut self) -> Result<&Vec<Token>, &Vec<Diagnostic>> {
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
                String::new(),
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
            "constraint" => TokenType::Constraint,
            "where" => TokenType::Where,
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

    /// An escape sequence starting at the next grapheme, a `\\`. Returns
    /// `None` after reporting an error if it is invalid.
    fn escape(&mut self) -> Option<char> {
        let escape_column = self.column();
        self.next(); // consume the backslash
        let Some(escape) = self.next() else {
            self.error(escape_column, "expected character after '\\'");
            return None;
        };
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
                if digits.len() != 4 && digits.len() != 6 {
                    self.error(self.last_column(), "expected 4 or 6 hex digits after \\u");
                    return None;
                }
                // Fails for surrogates and values above 0x10FFFF. Parsing
                // can also fail if a digit carries a combining mark.
                let c = u32::from_str_radix(&digits, 16)
                    .ok()
                    .and_then(char::from_u32);
                let Some(c) = c else {
                    self.error(
                        escape_column,
                        format!("\\{escape}{digits} is not a valid Unicode character"),
                    );
                    return None;
                };
                c
            }
            _ => {
                self.error(
                    escape_column,
                    format!("invalid escape sequence: \\{escape}"),
                );
                return None;
            }
        };
        Some(c)
    }

    /// A character literal; the opening `'` at `column` is already consumed.
    fn character(&mut self, column: usize) {
        if self.peek().is_none() {
            self.error(self.last_column(), "expected character after '");
            return;
        }
        let mut char_value = String::with_capacity(1);
        let mut char_len = 0;
        while let Some(grapheme) = self.peek() {
            if grapheme == "\\" {
                match self.escape() {
                    Some(c) => char_value.push(c),
                    // Already reported; at the end of the line there is no
                    // closing ' to find.
                    None if self.peek().is_none() => return,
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
                match self.escape() {
                    Some(c) => string_value.push(c),
                    None if self.peek().is_none() => return,
                    None => {}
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
            Token::new(
                TokenType::String,
                "\u{7}\u{0}5á\u{01F600}®".to_owned(),
                7,
                1,
            ),
            Token::new(TokenType::Char, "a".to_owned(), 8, 1),
            Token::new(TokenType::Char, "≈".to_owned(), 9, 1),
            Token::new(TokenType::Equal, "=".to_owned(), 10, 1),
            Token::new(TokenType::Operator, "-".to_owned(), 11, 1),
            Token::new(TokenType::Operator, "-".to_owned(), 11, 2),
            Token::new(TokenType::Lbrace, "{".to_owned(), 13, 1),
            Token::new(TokenType::Rbrace, "}".to_owned(), 13, 2),
            Token::new(TokenType::Lparen, "(".to_owned(), 14, 1),
            Token::new(TokenType::Rparen, ")".to_owned(), 14, 2),
            Token::new(TokenType::EOF, String::new(), 15, 1),
        ];
        let mut lexer = Lexer::new(source);
        let result = lexer.tokenize();
        assert!(result.is_ok());
        assert_eq!(result.unwrap(), &expected_output);
    }

    /// Lexes `source`, which must fail, and returns `(column, message)` for
    /// each error.
    fn errors(source: &str) -> Vec<(usize, String)> {
        let mut lexer = Lexer::new(source);
        let errors = lexer.tokenize().expect_err("source should not lex");
        errors
            .iter()
            .map(|e| (e.column, e.message.clone()))
            .collect()
    }

    #[test]
    fn test_lexer_invalid_unicode_escape() {
        let message = |s: &str| format!("{s} is not a valid Unicode character");
        // A surrogate, and a value above 0x10FFFF.
        assert_eq!(errors(r#""\uD800""#), vec![(2, message(r"\uD800"))]);
        assert_eq!(errors(r"'\U110000'")[0], (2, message(r"\U110000")));
    }

    #[test]
    fn test_lexer_bad_escape_reported_once() {
        let invalid = |column| vec![(column, r"invalid escape sequence: \q".to_owned())];
        assert_eq!(errors(r"c = '\q'"), invalid(6));
        assert_eq!(errors(r#"s = "a\qb""#), invalid(7));
        assert_eq!(
            errors(r#"s = "a\"#),
            vec![(7, r"expected character after '\'".to_owned())]
        );
    }

    #[test]
    fn test_lexer_quote_at_end_of_line() {
        assert_eq!(
            errors("c = '"),
            vec![(5, "expected character after '".to_owned())]
        );
    }

    #[test]
    fn test_lexer_exponent_at_end_of_line() {
        let source = "1e5\n2e+5\n3E-5";
        let expected_output = vec![
            Token::new(TokenType::Float, "1e5".to_owned(), 1, 1),
            Token::new(TokenType::Float, "2e+5".to_owned(), 2, 1),
            Token::new(TokenType::Float, "3E-5".to_owned(), 3, 1),
            Token::new(TokenType::EOF, String::new(), 3, 5),
        ];
        let mut lexer = Lexer::new(source);
        assert_eq!(lexer.tokenize(), Ok(&expected_output));
    }
}
