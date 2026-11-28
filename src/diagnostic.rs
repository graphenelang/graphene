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
        writeln!(f, "{} | {}", self.line_number, self.line)?;
        let mut i = 0;
        while i < self.column + 3 {
            write!(f, " ")?;
            i += 1;
        }

        write!(f, "^ {}", self.message)
    }
}

impl std::error::Error for Diagnostic {}
