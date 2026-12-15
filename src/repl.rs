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

//! Support for the interactive session.

use bumpalo::Bump;

use crate::lexer::Lexer;
use crate::parser::unclosed_delimiters;
use crate::source::SourceMap;

/// True if `text` can't be a whole REPL entry yet, because a `(` or `{` in it
/// is still open.
///
/// Text that doesn't lex counts as finished, so its errors are shown right
/// away instead of waiting for more lines. So does text with extra closers,
/// which the parser reports.
#[must_use]
pub fn needs_more_input(text: &str) -> bool {
    let mut map = SourceMap::new();
    let id = map.add_file("<input>", text);
    let arena = Bump::new();
    Lexer::new(&map[id], &arena)
        .tokenize()
        .is_ok_and(|tokens| !unclosed_delimiters(tokens).is_empty())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn open_delimiters_need_more() {
        assert!(needs_more_input("fn f() {"));
        assert!(needs_more_input("f(1,"));
        assert!(needs_more_input("fn f() {\n  g(\n    1)"));
    }

    #[test]
    fn closed_input_is_finished() {
        assert!(!needs_more_input(""));
        assert!(!needs_more_input("x = 1"));
        assert!(!needs_more_input("fn f() {\n  g(1)\n}"));
    }

    #[test]
    fn extra_closers_are_finished() {
        assert!(!needs_more_input("}"));
        assert!(!needs_more_input("f(1))"));
    }

    #[test]
    fn delimiters_in_literals_and_comments_are_ignored() {
        assert!(!needs_more_input(r#"x = "{(""#));
        assert!(!needs_more_input("x = '{'"));
        assert!(!needs_more_input("x = 1 // {"));
    }

    #[test]
    fn lex_errors_are_finished() {
        assert!(!needs_more_input("fn f() { \"abc"));
    }

    #[test]
    fn square_brackets_are_not_tracked() {
        assert!(!needs_more_input("fn [(a: Int, i: Int) { a }"));
        assert!(!needs_more_input("x = a["));
    }
}
