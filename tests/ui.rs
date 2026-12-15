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

//! UI tests: each `tests/ui/NAME.gr` is checked, and its diagnostics are
//! rendered without color and compared with `NAME.stderr` (Unicode) and, if it
//! exists, `NAME.ascii.stderr`.
//!
//! Run with `BLESS=1` to write the expected files from the actual output
//! instead. Review the diff before committing it.

use std::env;
use std::fs;
use std::path::{Path, PathBuf};

use bumpalo::Bump;
use graphene::diagnostic::Diagnostic;
use graphene::diagnostic::render::{Charset, Emitter};
use graphene::lexer::Lexer;
use graphene::parser::Parser;
use graphene::source::{FileId, SourceMap};
use unicode_normalization::UnicodeNormalization;

/// Lexes and parses the file, as the compiler does, and returns every
/// diagnostic.
fn check(map: &SourceMap, id: FileId) -> Vec<Diagnostic> {
    let file = &map[id];
    let arena = Bump::new();
    match Lexer::new(file, &arena).tokenize() {
        Err(errors) => errors,
        Ok(tokens) => Parser::new(file, tokens, &arena)
            .parse()
            .err()
            .unwrap_or_default(),
    }
}

/// What the compiler would print for `path` in `charset`, without color.
fn render(path: &Path, charset: Charset) -> String {
    let source = fs::read_to_string(path).expect("test source should be readable");
    let name = path
        .file_name()
        .expect("test sources are files")
        .to_string_lossy();
    let mut map = SourceMap::new();
    let id = map.add_file(name, source.nfc().collect::<String>());

    let diagnostics = check(&map, id);
    let emitter = Emitter::new(charset);
    let text: String = diagnostics
        .iter()
        .map(|diagnostic| emitter.render(diagnostic, &map))
        .chain(emitter.summary(diagnostics.len()))
        .collect();
    anstream::adapter::strip_str(&text).to_string()
}

/// Every `.gr` file in `tests/ui`, sorted.
fn cases() -> Vec<PathBuf> {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/ui");
    let mut cases: Vec<PathBuf> = fs::read_dir(&dir)
        .expect("tests/ui should exist")
        .map(|entry| entry.expect("tests/ui should be readable").path())
        .filter(|path| path.extension().is_some_and(|extension| extension == "gr"))
        .collect();
    cases.sort();
    cases
}

#[test]
fn ui() {
    let bless = env::var_os("BLESS").is_some();
    let cases = cases();
    assert!(!cases.is_empty(), "no UI tests found");

    let mut failures = Vec::new();
    for case in &cases {
        // The Unicode output is always checked; ASCII only where a case asks.
        for (extension, charset, required) in [
            ("stderr", Charset::Unicode, true),
            ("ascii.stderr", Charset::Ascii, false),
        ] {
            let expected_path = case.with_extension(extension);
            if !required && !expected_path.exists() {
                continue;
            }
            let actual = render(case, charset);
            if bless {
                fs::write(&expected_path, &actual).expect("expected file should be writable");
                continue;
            }
            match fs::read_to_string(&expected_path) {
                Ok(expected) if expected == actual => {}
                Ok(expected) => failures.push(format!(
                    "{}:\n--- expected\n{expected}--- actual\n{actual}",
                    expected_path.display()
                )),
                Err(_) => failures.push(format!(
                    "{} is missing; run with BLESS=1 to create it",
                    expected_path.display()
                )),
            }
        }
    }
    assert!(
        failures.is_empty(),
        "{} UI test(s) failed:\n\n{}",
        failures.len(),
        failures.join("\n")
    );
}
