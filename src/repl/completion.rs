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

//! Tab completion in the REPL, for typing non-ASCII characters.

use reedline::{Completer, CompletionResult, Span, Suggestion};

use super::{code_point, symbols};

/// Completes the backslash word just before the cursor: `\u{3BB}` to its
/// character, or a name such as `\le` to `≤`. A name that's the start of
/// several names offers them all.
///
/// With nothing to complete, the one suggestion is a tab at the cursor. The
/// REPL accepts a lone suggestion at once, so Tab then types a tab, as it
/// would without completion. (Opening the menu counts as handled even when
/// it's empty, so a key binding can't fall back to a tab on its own.)
pub struct SymbolCompleter;

impl Completer for SymbolCompleter {
    fn complete(&mut self, line: &str, pos: usize) -> CompletionResult {
        let suggestions = backslash_completions(&line[..pos])
            .unwrap_or_else(|| vec![insertion("\t", Span::new(pos, pos), None)]);
        CompletionResult::fresh(suggestions)
    }
}

/// The completions for the backslash word that `before` ends with, or `None`
/// if there's no such word or nothing completes it. Each suggestion replaces
/// the whole word, backslash included.
fn backslash_completions(before: &str) -> Option<Vec<Suggestion>> {
    let start = before.rfind('\\')?;
    let word = &before[start + 1..];
    // No name contains whitespace, and a word running past a line break
    // isn't one the user is typing now. An empty word would match every name.
    if word.is_empty() || word.contains(char::is_whitespace) {
        return None;
    }
    let span = Span::new(start, before.len());
    let suggestions = match code_point::from_escape(word) {
        Some(c) => vec![insertion(&c.to_string(), span, None)],
        None => symbols::with_prefix(word)
            .iter()
            .map(|entry| {
                let shown = format!("\\{} {}", entry.name, entry.text);
                insertion(entry.text, span, Some(shown))
            })
            .collect(),
    };
    (!suggestions.is_empty()).then_some(suggestions)
}

/// A suggestion that puts `text` in place of `span`, shown in the menu as
/// `shown` if given, or else as `text`.
fn insertion(text: &str, span: Span, shown: Option<String>) -> Suggestion {
    Suggestion {
        value: text.to_owned(),
        display_override: shown,
        span,
        append_whitespace: false,
        ..Suggestion::default()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The suggestions for `line` with the cursor at the end, as (value,
    /// start, end) triples.
    fn complete(line: &str) -> Vec<(String, usize, usize)> {
        complete_at(line, line.len())
    }

    fn complete_at(line: &str, pos: usize) -> Vec<(String, usize, usize)> {
        SymbolCompleter
            .complete(line, pos)
            .suggestions()
            .iter()
            .map(|s| (s.value.clone(), s.span.start, s.span.end))
            .collect()
    }

    fn tab_at(pos: usize) -> Vec<(String, usize, usize)> {
        vec![("\t".to_owned(), pos, pos)]
    }

    #[test]
    fn exact_name_comes_first() {
        let suggestions = complete("x \\le");
        assert_eq!(suggestions[0], ("≤".to_owned(), 2, 5));
        assert!(suggestions.len() > 1, "`\\le` starts `\\leq` and others");
    }

    #[test]
    fn unique_name() {
        assert_eq!(complete("\\lambda"), [("λ".to_owned(), 0, 7)]);
        assert_eq!(complete("\\:smile:"), [("😄".to_owned(), 0, 8)]);
    }

    #[test]
    fn menu_shows_name_and_character() {
        let result = SymbolCompleter.complete("\\lambda", 7);
        let shown = result.suggestions()[0].display_override.as_deref();
        assert_eq!(shown, Some("\\lambda λ"));
    }

    #[test]
    fn code_points() {
        assert_eq!(complete("a\\u{3bb}"), [("λ".to_owned(), 1, 8)]);
        assert_eq!(complete("a\\u{3bb"), [("λ".to_owned(), 1, 7)]);
        assert_eq!(complete("\\u{9}"), [("\t".to_owned(), 0, 5)]);
    }

    #[test]
    fn bad_code_point_is_a_tab() {
        assert_eq!(complete("\\u{D800}"), tab_at(8));
    }

    #[test]
    fn nothing_to_complete_is_a_tab() {
        assert_eq!(complete(""), tab_at(0));
        assert_eq!(complete("x = 1"), tab_at(5));
        assert_eq!(complete("\\"), tab_at(1));
        assert_eq!(complete("\\nosuchname"), tab_at(11));
        assert_eq!(complete("\\le "), tab_at(4));
        assert_eq!(complete("\\le)"), tab_at(4));
        assert_eq!(complete("\\le\nx"), tab_at(5));
    }

    #[test]
    fn only_text_before_the_cursor_counts() {
        // The cursor is after `\lambda`, and the `x` after it stays.
        assert_eq!(complete_at("\\lambda x", 7), [("λ".to_owned(), 0, 7)]);
        // The cursor is before the backslash.
        assert_eq!(complete_at("x \\lambda", 2), tab_at(2));
    }

    #[test]
    fn last_backslash_starts_the_word() {
        assert_eq!(complete("\\\\lambda"), [("λ".to_owned(), 1, 8)]);
    }

    #[test]
    fn spans_are_bytes() {
        // `λ` is two bytes and `漢` three, so the word starts at byte 6.
        assert_eq!(complete("λ漢 \\le")[0], ("≤".to_owned(), 6, 9));
    }

    #[test]
    fn later_line_of_an_entry() {
        assert_eq!(
            complete("fn f() {\n    \\alpha")[0],
            ("α".to_owned(), 13, 19)
        );
    }
}
