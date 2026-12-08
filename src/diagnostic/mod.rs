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

//! Errors and warnings about source code, and how they're shown.
//!
//! A [`Diagnostic`] is plain data: a message, labeled spans, notes, help, and
//! suggested edits. It's built with chained methods:
//!
//! ```
//! # use graphene::diagnostic::Diagnostic;
//! # use graphene::source::Span;
//! # let (open, close) = (Span::new(4, 5), Span::new(12, 13));
//! let diagnostic = Diagnostic::error("unclosed delimiter")
//!     .primary(close, "expected `)`")
//!     .secondary(open, "unclosed `(` opened here")
//!     .help("close the parameter list");
//! ```
//!
//! [`render::Emitter`] turns one into text for a terminal.

pub mod codes;
pub mod render;

use std::fmt;

use crate::source::Span;
use codes::Code;

/// How serious a diagnostic is. Notes and help also head the extra messages
/// attached to a diagnostic.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Level {
    Error,
    Warning,
    Note,
    Help,
}

impl fmt::Display for Level {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Level::Error => "error",
            Level::Warning => "warning",
            Level::Note => "note",
            Level::Help => "help",
        })
    }
}

/// A span to point at, with an optional message. A primary label marks where
/// the problem is; a secondary one marks something related, such as where a
/// delimiter was opened.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Label {
    pub span: Span,
    pub message: Option<String>,
    pub primary: bool,
}

/// A note or help message attached to a diagnostic. With a span, it's shown
/// with its own source snippet.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Child {
    pub level: Level,
    pub message: String,
    pub span: Option<Span>,
}

/// Replace the text at `span` with `replacement`. An empty span inserts, and
/// an empty replacement deletes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Edit {
    pub span: Span,
    pub replacement: String,
}

/// A fix the user could apply, shown as the edited source.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Suggestion {
    pub message: String,
    pub edits: Vec<Edit>,
}

/// An error or warning about the source.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Diagnostic {
    pub level: Level,
    pub code: Option<Code>,
    pub message: String,
    pub labels: Vec<Label>,
    pub children: Vec<Child>,
    pub suggestions: Vec<Suggestion>,
}

impl Diagnostic {
    /// A diagnostic with no labels, notes, or suggestions yet.
    #[must_use]
    pub fn new(level: Level, message: impl Into<String>) -> Self {
        Diagnostic {
            level,
            code: None,
            message: message.into(),
            labels: Vec::new(),
            children: Vec::new(),
            suggestions: Vec::new(),
        }
    }

    /// An error with no labels yet.
    #[must_use]
    pub fn error(message: impl Into<String>) -> Self {
        Self::new(Level::Error, message)
    }

    /// A warning with no labels yet.
    #[must_use]
    pub fn warning(message: impl Into<String>) -> Self {
        Self::new(Level::Warning, message)
    }

    /// Sets the error code, which `--explain` describes.
    #[must_use]
    pub fn code(mut self, code: Code) -> Self {
        self.code = Some(code);
        self
    }

    fn label(mut self, span: Span, message: Option<String>, primary: bool) -> Self {
        self.labels.push(Label {
            span,
            message,
            primary,
        });
        self
    }

    /// Points at `span` as the place the problem is, with no message of its
    /// own.
    #[must_use]
    pub fn at(self, span: Span) -> Self {
        self.label(span, None, true)
    }

    /// Points at `span` as the place the problem is.
    #[must_use]
    pub fn primary(self, span: Span, message: impl Into<String>) -> Self {
        self.label(span, Some(message.into()), true)
    }

    /// Points at `span` as something related to the problem.
    #[must_use]
    pub fn secondary(self, span: Span, message: impl Into<String>) -> Self {
        self.label(span, Some(message.into()), false)
    }

    fn child(mut self, level: Level, message: String, span: Option<Span>) -> Self {
        self.children.push(Child {
            level,
            message,
            span,
        });
        self
    }

    /// Adds a note: a fact that helps explain the problem.
    #[must_use]
    pub fn note(self, message: impl Into<String>) -> Self {
        self.child(Level::Note, message.into(), None)
    }

    /// Adds a note that points at `span`.
    #[must_use]
    pub fn span_note(self, span: Span, message: impl Into<String>) -> Self {
        self.child(Level::Note, message.into(), Some(span))
    }

    /// Adds help: advice on fixing the problem.
    #[must_use]
    pub fn help(self, message: impl Into<String>) -> Self {
        self.child(Level::Help, message.into(), None)
    }

    /// Adds help that points at `span`.
    #[must_use]
    pub fn span_help(self, span: Span, message: impl Into<String>) -> Self {
        self.child(Level::Help, message.into(), Some(span))
    }

    /// Suggests replacing the text at `span` with `replacement`.
    #[must_use]
    pub fn suggest(
        self,
        message: impl Into<String>,
        span: Span,
        replacement: impl Into<String>,
    ) -> Self {
        let edit = Edit {
            span,
            replacement: replacement.into(),
        };
        self.suggest_edits(message, vec![edit])
    }

    /// Suggests several edits that together make one fix.
    #[must_use]
    pub fn suggest_edits(mut self, message: impl Into<String>, edits: Vec<Edit>) -> Self {
        self.suggestions.push(Suggestion {
            message: message.into(),
            edits,
        });
        self
    }

    /// The span of the first primary label, if there is one.
    #[must_use]
    pub fn primary_span(&self) -> Option<Span> {
        self.labels
            .iter()
            .find(|label| label.primary)
            .map(|label| label.span)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn builder_collects_everything() {
        let diagnostic = Diagnostic::error("bad")
            .secondary(Span::new(0, 1), "related")
            .primary(Span::new(4, 6), "here")
            .note("a note")
            .suggest("fix it", Span::empty_at(6), ")");
        assert_eq!(diagnostic.level, Level::Error);
        assert_eq!(diagnostic.labels.len(), 2);
        assert_eq!(diagnostic.primary_span(), Some(Span::new(4, 6)));
        assert_eq!(diagnostic.children[0].level, Level::Note);
        assert_eq!(diagnostic.suggestions[0].edits[0].replacement, ")");
    }
}
