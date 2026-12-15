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

//! Interned strings.
//!
//! Every distinct string is stored once, and a [`Symbol`] names it with a
//! small number. Comparing two symbols compares numbers, not text.
//!
//! Each thread has its own interner, made the first time the thread uses one.
//! A symbol means nothing on any other thread. The interner's text is never
//! freed: a compilation keeps its names until the process exits, and the REPL
//! only adds the distinct names typed into it.
//!
//! Symbols the compiler needs by name, such as keywords and punctuation, are
//! interned first in every interner, so they're constants in [`sym`].

use std::cell::RefCell;
use std::fmt;

use bumpalo::Bump;
use rustc_hash::FxHashMap;

/// An interned string. Equal strings get equal symbols on the same thread.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct Symbol(u32);

impl Symbol {
    /// The symbol for `text`, interning it if it's new.
    #[must_use]
    pub fn intern(text: &str) -> Symbol {
        INTERNER.with_borrow_mut(|interner| interner.intern(text))
    }

    /// The text the symbol stands for.
    ///
    /// # Panics
    ///
    /// Panics if the symbol came from another thread's interner and is out of
    /// range for this one.
    #[must_use]
    pub fn as_str(self) -> &'static str {
        INTERNER.with_borrow(|interner| interner.strings[self.0 as usize])
    }
}

impl fmt::Display for Symbol {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

impl fmt::Debug for Symbol {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{:?}", self.as_str())
    }
}

struct Interner {
    /// Holds the text. It's leaked, so the text can be `'static` without
    /// `unsafe`.
    text: &'static Bump,
    symbols: FxHashMap<&'static str, Symbol>,
    /// Each symbol's text, indexed by its number.
    strings: Vec<&'static str>,
}

impl Interner {
    /// An interner holding the pre-interned symbols, numbered as [`sym`]
    /// expects.
    fn new() -> Self {
        let mut interner = Interner {
            text: Box::leak(Box::new(Bump::new())),
            symbols: FxHashMap::default(),
            strings: Vec::new(),
        };
        for text in sym::PREINTERNED {
            interner.intern(text);
        }
        interner
    }

    fn intern(&mut self, text: &str) -> Symbol {
        if let Some(&symbol) = self.symbols.get(text) {
            return symbol;
        }
        let symbol = Symbol(
            u32::try_from(self.strings.len())
                .expect("a program has fewer than 2^32 distinct names"),
        );
        let text: &'static str = self.text.alloc_str(text);
        self.strings.push(text);
        self.symbols.insert(text, symbol);
        symbol
    }
}

thread_local! {
    static INTERNER: RefCell<Interner> = RefCell::new(Interner::new());
}

/// Declares the pre-interned symbols: a constant for each, numbered in order,
/// and the list every interner starts with.
macro_rules! symbols {
    ($($name:ident: $text:literal),* $(,)?) => {
        /// Symbols every interner starts with.
        pub mod sym {
            use super::Symbol;

            /// The text of each constant below, in the order they're numbered.
            pub(super) const PREINTERNED: &[&str] = &[$($text),*];

            symbols!(@number 0; $($name: $text,)*);
        }
    };
    (@number $index:expr;) => {};
    (@number $index:expr; $name:ident: $text:literal, $($rest:tt)*) => {
        #[doc = concat!("`", $text, "`")]
        pub const $name: Symbol = Symbol($index);
        symbols!(@number $index + 1; $($rest)*);
    };
}

symbols! {
    EMPTY: "",

    // Punctuation with token types of its own.
    LBRACE: "{",
    RBRACE: "}",
    LPAREN: "(",
    RPAREN: ")",
    EQUAL: "=",
    COLON: ":",
    COMMA: ",",
    DOT: ".",
    AT: "@",

    // Operators the parser looks for.
    LT: "<",
    GT: ">",
    LBRACKET: "[",
    RBRACKET: "]",
    SEMICOLON: ";",
    PLUS: "+",
    MINUS: "-",
    STAR: "*",
    AMPERSAND: "&",
    QUESTION: "?",

    // Keywords.
    BREAK: "break",
    CONST: "const",
    CONSTRAINT: "constraint",
    CONTINUE: "continue",
    DECORATOR: "decorator",
    DYN: "dyn",
    ELSE: "else",
    ELSEIF: "elseif",
    ENTITY: "entity",
    ENUM: "enum",
    EXTERN: "extern",
    FALSE: "false",
    FN: "fn",
    FOR: "for",
    IF: "if",
    IN: "in",
    MACRO: "macro",
    MATCH: "match",
    MUT: "mut",
    NULL: "null",
    SYSTEM: "system",
    TRUE: "true",
    WHERE: "where",
    WHILE: "while",

    // Names with a meaning in some places.
    ON_INIT: "onInit",
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn equal_text_gives_equal_symbols() {
        let a = Symbol::intern("position");
        assert_eq!(Symbol::intern("position"), a);
        assert_ne!(Symbol::intern("velocity"), a);
        assert_eq!(a.as_str(), "position");
    }

    #[test]
    fn preinterned_symbols_match_their_text() {
        assert_eq!(Symbol::intern(""), sym::EMPTY);
        assert_eq!(Symbol::intern("<"), sym::LT);
        assert_eq!(Symbol::intern("while"), sym::WHILE);
        assert_eq!(Symbol::intern("onInit"), sym::ON_INIT);
        assert_eq!(sym::ON_INIT.as_str(), "onInit");
    }

    #[test]
    fn every_preinterned_symbol_is_distinct() {
        let numbers: Vec<u32> = sym::PREINTERNED
            .iter()
            .map(|text| Symbol::intern(text).0)
            .collect();
        let expected: Vec<u32> = (0..).take(numbers.len()).collect();
        assert_eq!(numbers, expected, "a pre-interned text is listed twice");
    }

    #[test]
    fn symbols_display_as_their_text() {
        let symbol = Symbol::intern("a\"b");
        assert_eq!(symbol.to_string(), "a\"b");
        assert_eq!(format!("{symbol:?}"), r#""a\"b""#);
    }
}
