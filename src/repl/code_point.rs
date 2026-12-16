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

//! Typing any character in the REPL by its code point, as `\u{3BB}` for
//! `λ`. This covers whatever the table of named characters doesn't.

/// The character that `escape`, the text after a backslash, asks for: `u{`,
/// then 1 to 6 hex digits in either case, then an optional `}`. `None` if
/// `escape` isn't of that form, or its value isn't a Unicode scalar value
/// (it's past `10FFFF` or a surrogate).
///
/// Control characters are allowed, as the compiler allows them. The line
/// editor draws a tab as spaces to the next stop, a newline as a line break,
/// and any other control character in caret notation, such as `^G`.
///
/// This is only for the REPL's completion. Escapes in literals are `\u`
/// with exactly 4 or 6 digits and no braces, so the brace keeps this from
/// being read as one, or as a name like `\upsilon`.
#[must_use]
pub fn from_escape(escape: &str) -> Option<char> {
    let body = escape.strip_prefix("u{")?;
    let digits = body.strip_suffix('}').unwrap_or(body);
    // `from_str_radix` would also take a leading `+`, so the digits are
    // checked first.
    Some(digits)
        .filter(|digits| (1..=6).contains(&digits.len()))
        .filter(|digits| digits.bytes().all(|byte| byte.is_ascii_hexdigit()))
        .and_then(|digits| u32::from_str_radix(digits, 16).ok())
        .and_then(char::from_u32)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn closed_and_open_braces() {
        assert_eq!(from_escape("u{3bb}"), Some('λ'));
        assert_eq!(from_escape("u{3bb"), Some('λ'));
    }

    #[test]
    fn either_case_and_any_length_up_to_six() {
        assert_eq!(from_escape("u{3BB}"), Some('λ'));
        assert_eq!(from_escape("u{41}"), Some('A'));
        assert_eq!(from_escape("u{a}"), Some('\n'));
        assert_eq!(from_escape("u{1F600}"), Some('😀'));
        assert_eq!(from_escape("u{00003bb}"), None, "seven digits");
        assert_eq!(from_escape("u{0003bb}"), Some('λ'));
    }

    #[test]
    fn needs_digits() {
        assert_eq!(from_escape("u{"), None);
        assert_eq!(from_escape("u{}"), None);
    }

    #[test]
    fn only_hex_digits() {
        assert_eq!(from_escape("u{3bg}"), None);
        assert_eq!(from_escape("u{+41}"), None);
        assert_eq!(from_escape("u{ 41}"), None);
        assert_eq!(from_escape("u{41}}"), None);
        assert_eq!(from_escape("u{41}x"), None);
    }

    #[test]
    fn needs_the_u_and_brace() {
        assert_eq!(from_escape("u3bb"), None);
        assert_eq!(from_escape("U{3bb}"), None);
        assert_eq!(from_escape("x{3bb}"), None);
        assert_eq!(from_escape("upsilon"), None);
        assert_eq!(from_escape(""), None);
    }

    #[test]
    fn only_scalar_values() {
        assert_eq!(from_escape("u{10FFFF}"), Some('\u{10FFFF}'));
        assert_eq!(from_escape("u{110000}"), None);
        assert_eq!(from_escape("u{D800}"), None);
        assert_eq!(from_escape("u{DFFF}"), None);
        assert_eq!(from_escape("u{E000}"), Some('\u{E000}'));
    }

    #[test]
    fn control_characters() {
        assert_eq!(from_escape("u{0}"), Some('\0'));
        assert_eq!(from_escape("u{9}"), Some('\t'));
        assert_eq!(from_escape("u{7}"), Some('\u{7}'));
        assert_eq!(from_escape("u{1B}"), Some('\u{1B}'));
        assert_eq!(from_escape("u{7F}"), Some('\u{7F}'));
        assert_eq!(from_escape("u{9F}"), Some('\u{9F}'));
    }

    #[test]
    fn combining_characters() {
        assert_eq!(from_escape("u{301}"), Some('\u{301}'));
    }
}
