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

//! Error codes, and the explanations `--explain` prints for them.
//!
//! Codes are numbered in the order they were added and never reused. Each has
//! an Org file in `explanations/`, compiled in.

use std::fmt;
use std::str::FromStr;

/// An error code such as `E0001`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct Code(u16);

impl fmt::Display for Code {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "E{:04}", self.0)
    }
}

/// The text given was not of the form `E` followed by digits.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ParseCodeError;

impl fmt::Display for ParseCodeError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("error codes look like E0001")
    }
}

impl std::error::Error for ParseCodeError {}

impl FromStr for Code {
    type Err = ParseCodeError;

    /// Parses `E0001`, `e0001`, or just `0001`.
    fn from_str(text: &str) -> Result<Self, Self::Err> {
        let digits = text.strip_prefix(['E', 'e']).unwrap_or(text);
        if digits.is_empty() || !digits.bytes().all(|b| b.is_ascii_digit()) {
            return Err(ParseCodeError);
        }
        digits.parse().map(Code).map_err(|_| ParseCodeError)
    }
}

impl Code {
    /// The explanation of this code, or `None` if no such code exists.
    #[must_use]
    pub fn explanation(self) -> Option<&'static str> {
        CODES
            .iter()
            .find(|(code, _)| *code == self)
            .map(|(_, text)| *text)
    }
}

/// A delimiter such as `(` or `{` was opened and the file ended before it
/// was closed.
pub const UNCLOSED_DELIMITER: Code = Code(1);
/// Something other than a variable, dereference, or field was assigned to.
pub const INVALID_ASSIGNMENT_TARGET: Code = Code(2);
/// A `where` requirement other than a function had decorators.
pub const DECORATED_NON_FUNCTION_REQUIREMENT: Code = Code(3);
/// A function was named with a lone `=`, which always means assignment.
pub const ASSIGNMENT_AS_OPERATOR_NAME: Code = Code(4);
/// A string or character literal reached the end of its line unclosed.
pub const UNTERMINATED_LITERAL: Code = Code(5);
/// A backslash in a literal was followed by something that isn't an escape.
pub const UNKNOWN_ESCAPE: Code = Code(6);
/// A `\u` escape had the wrong number of digits or named no character.
pub const INVALID_UNICODE_ESCAPE: Code = Code(7);
/// A number literal had two fractional parts or exponents, or a part with no
/// digits.
pub const MALFORMED_NUMBER: Code = Code(8);

/// Every code, with its explanation.
const CODES: &[(Code, &str)] = &[
    (UNCLOSED_DELIMITER, include_str!("explanations/E0001.org")),
    (
        INVALID_ASSIGNMENT_TARGET,
        include_str!("explanations/E0002.org"),
    ),
    (
        DECORATED_NON_FUNCTION_REQUIREMENT,
        include_str!("explanations/E0003.org"),
    ),
    (
        ASSIGNMENT_AS_OPERATOR_NAME,
        include_str!("explanations/E0004.org"),
    ),
    (UNTERMINATED_LITERAL, include_str!("explanations/E0005.org")),
    (UNKNOWN_ESCAPE, include_str!("explanations/E0006.org")),
    (
        INVALID_UNICODE_ESCAPE,
        include_str!("explanations/E0007.org"),
    ),
    (MALFORMED_NUMBER, include_str!("explanations/E0008.org")),
];

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn codes_display_with_four_digits() {
        assert_eq!(Code(1).to_string(), "E0001");
        assert_eq!(Code(1234).to_string(), "E1234");
    }

    #[test]
    fn codes_parse() {
        assert_eq!("E0007".parse(), Ok(Code(7)));
        assert_eq!("e7".parse(), Ok(Code(7)));
        assert_eq!("0007".parse(), Ok(Code(7)));
        assert_eq!("E".parse::<Code>(), Err(ParseCodeError));
        assert_eq!("X0001".parse::<Code>(), Err(ParseCodeError));
        assert_eq!("E-1".parse::<Code>(), Err(ParseCodeError));
    }

    #[test]
    fn every_code_is_explained_once() {
        for (i, (code, text)) in CODES.iter().enumerate() {
            assert!(!text.trim().is_empty(), "{code} has an empty explanation");
            assert!(
                CODES[..i].iter().all(|(other, _)| other != code),
                "{code} is listed twice"
            );
        }
    }

    #[test]
    fn codes_are_numbered_in_order() {
        for (i, (code, _)) in CODES.iter().enumerate() {
            assert_eq!(usize::from(code.0), i + 1, "{code} is out of order");
        }
    }
}
