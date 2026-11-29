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

use std::fmt;

use unicode_segmentation::UnicodeSegmentation;
use unicode_width::UnicodeWidthStr;

/// An error at a position in the source, reported by the lexer or parser.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Diagnostic {
    pub message: String,
    /// The text of the line the error is on.
    pub line: String,
    pub line_number: usize,
    /// 1-based grapheme column.
    pub column: usize,
}

impl Diagnostic {
    #[must_use]
    pub fn new(message: impl Into<String>, line: &str, line_number: usize, column: usize) -> Self {
        Diagnostic {
            message: message.into(),
            line: line.to_owned(),
            line_number,
            column,
        }
    }
}

impl fmt::Display for Diagnostic {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let gutter = format!("{} | ", self.line_number);
        writeln!(f, "{gutter}{}", self.line)?;

        // Pad to the caret by the width each grapheme is displayed at. Tabs are
        // copied, since their width depends on the terminal.
        write!(f, "{:1$}", "", gutter.len())?;
        for grapheme in self.line.graphemes(true).take(self.column - 1) {
            if grapheme == "\t" {
                f.write_str(grapheme)?;
            } else {
                write!(f, "{:1$}", "", grapheme.width())?;
            }
        }

        write!(f, "^ {}", self.message)
    }
}

impl std::error::Error for Diagnostic {}

#[cfg(test)]
mod tests {
    use super::*;

    /// The caret line of an error at `column`, up to the caret.
    fn padding(line: &str, line_number: usize, column: usize) -> String {
        let output = Diagnostic::new("message", line, line_number, column).to_string();
        let caret_line = output.lines().last().unwrap();
        caret_line.strip_suffix("^ message").unwrap().to_owned()
    }

    #[test]
    fn caret_accounts_for_line_number_width() {
        assert_eq!(padding("a = $", 9, 5), " ".repeat("9 | a = ".len()));
        assert_eq!(padding("a = $", 10, 5), " ".repeat("10 | a = ".len()));
        assert_eq!(padding("a = $", 1234, 5), " ".repeat("1234 | a = ".len()));
    }

    #[test]
    fn caret_accounts_for_grapheme_width() {
        // A tab is copied to the caret line.
        assert_eq!(padding("\ta $", 1, 4), "    \t  ");
        // Two columns wide on screen.
        assert_eq!(padding("漢字$", 1, 3), " ".repeat(4 + 4));
        // One grapheme, two chars, one column wide.
        assert_eq!(padding("x\u{301}$", 1, 2), " ".repeat(4 + 1));
    }

    #[test]
    fn caret_at_start_and_end_of_line() {
        assert_eq!(padding("ab", 1, 1), " ".repeat(4));
        assert_eq!(padding("ab", 1, 3), " ".repeat(4 + 2));
    }
}
