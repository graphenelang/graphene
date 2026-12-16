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

//! Named characters for typing non-ASCII text in the REPL, such as `\le`
//! for `≤` or `\:smile:` for `😄`. The names are Julia's, from LaTeX and
//! from emoji short names.

use std::sync::LazyLock;

/// A character, or short sequence of them, that the REPL inserts for a
/// backslash name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct NamedCharacter {
    /// The name, without its leading backslash, e.g. `le`.
    pub name: &'static str,
    /// The text it stands for, in NFC, e.g. `≤`.
    pub text: &'static str,
}

/// The table's source: `#` comment lines, then one `name<TAB>text` line per
/// entry, sorted by name.
const SOURCE: &str = include_str!("symbols.tsv");

/// Every named character, sorted by name, byte by byte.
static TABLE: LazyLock<Vec<NamedCharacter>> = LazyLock::new(|| parse(SOURCE));

/// Reads the table. Lines that aren't comments and have no tab are left out;
/// a test checks there are none.
fn parse(source: &'static str) -> Vec<NamedCharacter> {
    source
        .lines()
        .filter(|line| !line.starts_with('#'))
        .filter_map(|line| line.split_once('\t'))
        .map(|(name, text)| NamedCharacter { name, text })
        .collect()
}

/// The named characters whose names start with `prefix`, in name order. An
/// exact match, if there is one, comes first.
#[must_use]
pub fn with_prefix(prefix: &str) -> &'static [NamedCharacter] {
    let table = TABLE.as_slice();
    // In a sorted table, the names with a given prefix are a run that begins
    // at the first name not less than the prefix.
    let start = table.partition_point(|entry| entry.name < prefix);
    let rest = &table[start..];
    let len = rest.partition_point(|entry| entry.name.starts_with(prefix));
    &rest[..len]
}

#[cfg(test)]
mod tests {
    use super::*;
    use unicode_normalization::UnicodeNormalization;

    fn names(entries: &[NamedCharacter]) -> Vec<&str> {
        entries.iter().map(|entry| entry.name).collect()
    }

    #[test]
    fn every_entry_line_parses() {
        let entry_lines = SOURCE.lines().filter(|line| !line.starts_with('#'));
        assert_eq!(entry_lines.count(), TABLE.len());
    }

    #[test]
    fn names_are_sorted_and_unique() {
        assert!(TABLE.is_sorted_by(|a, b| a.name < b.name));
    }

    #[test]
    fn entries_are_nonempty_nfc() {
        for entry in TABLE.iter() {
            assert!(!entry.name.is_empty(), "empty name for {:?}", entry.text);
            assert!(!entry.text.is_empty(), "empty text for \\{}", entry.name);
            assert_eq!(
                entry.text.nfc().collect::<String>(),
                entry.text,
                "\\{} isn't NFC",
                entry.name
            );
        }
    }

    #[test]
    fn exact_name_comes_first() {
        let matches = with_prefix("le");
        assert_eq!(
            matches[0],
            NamedCharacter {
                name: "le",
                text: "≤"
            }
        );
        assert!(names(matches).contains(&"leq"));
        assert!(names(matches).contains(&"leftarrow"));
        assert!(names(matches).iter().all(|name| name.starts_with("le")));
    }

    #[test]
    fn whole_run_is_found() {
        let expected: Vec<&str> = TABLE
            .iter()
            .map(|entry| entry.name)
            .filter(|name| name.starts_with("sq"))
            .collect();
        assert_eq!(names(with_prefix("sq")), expected);
    }

    #[test]
    fn emoji_and_sub_and_superscripts() {
        assert_eq!(with_prefix(":smile:")[0].text, "😄");
        assert_eq!(with_prefix("_1")[0].text, "₁");
        assert_eq!(with_prefix("^2")[0].text, "²");
    }

    #[test]
    fn normalized_on_load() {
        // U+2126 OHM SIGN is NFC-equivalent to the Greek capital omega.
        assert_eq!(with_prefix("ohm")[0].text, "\u{3A9}");
    }

    #[test]
    fn unknown_prefix_matches_nothing() {
        assert!(with_prefix("nosuchname").is_empty());
        assert!(with_prefix("~").is_empty());
    }

    #[test]
    fn empty_prefix_matches_everything() {
        assert_eq!(with_prefix("").len(), TABLE.len());
    }
}
