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

//! Source files and positions in them.
//!
//! Every file in a [`SourceMap`] gets its own range of byte offsets in one
//! shared address space, so a [`Span`] alone says which file it's in.

use unicode_segmentation::UnicodeSegmentation;

/// A range of bytes in a [`SourceMap`]'s address space, from `start`
/// (inclusive) to `end` (exclusive). An empty span marks a position between
/// two characters, such as the end of a file or a place to insert text.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub struct Span {
    pub start: usize,
    pub end: usize,
}

impl Span {
    /// The span from `start` to `end`. `start` must not be after `end`.
    #[must_use]
    pub const fn new(start: usize, end: usize) -> Self {
        debug_assert!(start <= end);
        Span { start, end }
    }

    /// An empty span at `position`.
    #[must_use]
    pub const fn empty_at(position: usize) -> Self {
        Span::new(position, position)
    }

    /// The smallest span covering both `self` and `other`.
    #[must_use]
    pub fn to(self, other: Span) -> Span {
        Span::new(self.start.min(other.start), self.end.max(other.end))
    }

    /// The empty span at the end of `self`.
    #[must_use]
    pub const fn shrink_to_end(self) -> Span {
        Span::empty_at(self.end)
    }

    /// The number of bytes in the span.
    #[must_use]
    pub const fn len(self) -> usize {
        self.end - self.start
    }

    /// True if the span covers no bytes.
    #[must_use]
    pub const fn is_empty(self) -> bool {
        self.start == self.end
    }
}

/// A 1-based line and column in a source file. The column counts graphemes,
/// not bytes or chars.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Location {
    pub line: usize,
    pub column: usize,
}

/// One file's text, and where it sits in the [`SourceMap`]'s address space.
#[derive(Debug, Clone)]
pub struct SourceFile {
    name: String,
    text: String,
    /// The offset of the first byte of `text` in the address space.
    start: usize,
    /// The offset in `text` where each line starts. The first is always 0.
    line_starts: Vec<usize>,
}

impl SourceFile {
    fn new(name: String, text: String, start: usize) -> Self {
        let line_starts = std::iter::once(0)
            .chain(text.match_indices('\n').map(|(i, _)| i + 1))
            .collect();
        SourceFile {
            name,
            text,
            start,
            line_starts,
        }
    }

    /// The name shown in diagnostics, e.g. a path or `<repl:3>`.
    #[must_use]
    pub fn name(&self) -> &str {
        &self.name
    }

    /// The file's whole text.
    #[must_use]
    pub fn text(&self) -> &str {
        &self.text
    }

    /// The offset of the file's first byte.
    #[must_use]
    pub fn start(&self) -> usize {
        self.start
    }

    /// The offset just past the file's last byte. Spans may end here, and the
    /// EOF token sits here.
    #[must_use]
    pub fn end(&self) -> usize {
        self.start + self.text.len()
    }

    /// True if `position` is in this file, counting its end.
    #[must_use]
    pub fn contains(&self, position: usize) -> bool {
        (self.start..=self.end()).contains(&position)
    }

    /// The offset in `text` of the address-space `position`, clamped to the
    /// file.
    fn local(&self, position: usize) -> usize {
        position.saturating_sub(self.start).min(self.text.len())
    }

    /// The text `span` covers, or `None` if it isn't in this file or doesn't
    /// fall on char boundaries.
    #[must_use]
    pub fn slice(&self, span: Span) -> Option<&str> {
        let start = span.start.checked_sub(self.start)?;
        let end = span.end.checked_sub(self.start)?;
        self.text.get(start..end)
    }

    /// The text before `position`, back to the start of the file.
    #[must_use]
    pub fn text_before(&self, position: usize) -> &str {
        self.text.get(..self.local(position)).unwrap_or_default()
    }

    /// The text after `position`, up to the end of the file.
    #[must_use]
    pub fn text_after(&self, position: usize) -> &str {
        self.text.get(self.local(position)..).unwrap_or_default()
    }

    /// The number of lines. A file ending in `\n` has an empty last line.
    #[must_use]
    pub fn line_count(&self) -> usize {
        self.line_starts.len()
    }

    /// The 0-based index of the line `position` is on.
    fn line_index(&self, position: usize) -> usize {
        let local = self.local(position);
        // `line_starts[0]` is 0, so at least one start is `<= local`.
        self.line_starts.partition_point(|&start| start <= local) - 1
    }

    /// The address-space offset where 1-based line `line` starts, or `None`
    /// if there's no such line.
    #[must_use]
    pub fn line_start(&self, line: usize) -> Option<usize> {
        let index = line.checked_sub(1)?;
        Some(self.start + self.line_starts.get(index)?)
    }

    /// The text of 1-based line `line`, without its line ending. Empty if
    /// there's no such line.
    #[must_use]
    pub fn line_text(&self, line: usize) -> &str {
        let Some(index) = line.checked_sub(1) else {
            return "";
        };
        let Some(&start) = self.line_starts.get(index) else {
            return "";
        };
        let end = self
            .line_starts
            .get(index + 1)
            .map_or(self.text.len(), |&next| next - 1);
        let text = self.text.get(start..end).unwrap_or_default();
        text.strip_suffix('\r').unwrap_or(text)
    }

    /// The line and column of `position`, which is clamped to the file.
    #[must_use]
    pub fn location(&self, position: usize) -> Location {
        let index = self.line_index(position);
        let line_start = self.line_starts[index];
        let before = self
            .text
            .get(line_start..self.local(position))
            .unwrap_or_default();
        Location {
            line: index + 1,
            column: before.graphemes(true).count() + 1,
        }
    }
}

/// Names a file in the [`SourceMap`] that added it. Index the map with it to
/// get the file.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct FileId(usize);

/// Every source file read so far, each with its own range of offsets.
#[derive(Debug, Clone, Default)]
pub struct SourceMap {
    files: Vec<SourceFile>,
}

impl std::ops::Index<FileId> for SourceMap {
    type Output = SourceFile;

    fn index(&self, id: FileId) -> &SourceFile {
        &self.files[id.0]
    }
}

impl SourceMap {
    /// An empty source map.
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    /// Adds a file. Its offsets start one past the end of the previous file,
    /// so a file's end offset never belongs to the next file too.
    ///
    /// This returns an id rather than the file, so the map isn't left
    /// borrowed and can be used for rendering while the file is in use.
    pub fn add_file(&mut self, name: impl Into<String>, text: impl Into<String>) -> FileId {
        let start = self.files.last().map_or(0, |file| file.end() + 1);
        self.files
            .push(SourceFile::new(name.into(), text.into(), start));
        FileId(self.files.len() - 1)
    }

    /// The file `position` is in, or `None` if it's in none of them.
    #[must_use]
    pub fn file(&self, position: usize) -> Option<&SourceFile> {
        // Files are in order of `start`, so this finds the last file starting
        // at or before `position`.
        let index = self
            .files
            .partition_point(|file| file.start <= position)
            .checked_sub(1)?;
        self.files.get(index).filter(|file| file.contains(position))
    }

    /// The file `position` is in, and its line and column there.
    #[must_use]
    pub fn lookup(&self, position: usize) -> Option<(&SourceFile, Location)> {
        self.file(position)
            .map(|file| (file, file.location(position)))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn location(line: usize, column: usize) -> Location {
        Location { line, column }
    }

    /// A map holding only `text`, as a file named `a`.
    fn one_file(text: &str) -> SourceMap {
        let mut map = SourceMap::new();
        map.add_file("a", text);
        map
    }

    fn first(map: &SourceMap) -> &SourceFile {
        &map.files[0]
    }

    #[test]
    fn spans_join_and_measure() {
        let a = Span::new(2, 5);
        let b = Span::new(8, 9);
        assert_eq!(a.to(b), Span::new(2, 9));
        assert_eq!(b.to(a), Span::new(2, 9));
        assert_eq!(a.len(), 3);
        assert!(Span::empty_at(4).is_empty());
        assert_eq!(a.shrink_to_end(), Span::empty_at(5));
    }

    #[test]
    fn locations_at_line_edges() {
        let map = one_file("ab\ncd\n");
        let file = first(&map);
        assert_eq!(file.location(0), location(1, 1));
        assert_eq!(file.location(2), location(1, 3)); // the `\n`
        assert_eq!(file.location(3), location(2, 1));
        assert_eq!(file.location(6), location(3, 1)); // end of file
        assert_eq!(file.line_count(), 3);
        assert_eq!(file.line_text(1), "ab");
        assert_eq!(file.line_text(3), "");
        assert_eq!(file.line_text(4), "");
    }

    #[test]
    fn last_line_without_newline() {
        let map = one_file("ab\ncd");
        let file = first(&map);
        assert_eq!(file.location(5), location(2, 3));
        assert_eq!(file.line_text(2), "cd");
    }

    #[test]
    fn carriage_returns_are_not_line_text() {
        let map = one_file("ab\r\ncd");
        let file = first(&map);
        assert_eq!(file.line_text(1), "ab");
        assert_eq!(file.location(4), location(2, 1));
    }

    #[test]
    fn columns_count_graphemes() {
        // `x` with a combining accent is one grapheme of three bytes, and 漢
        // is one grapheme of three bytes.
        let map = one_file("x\u{301}漢y");
        let file = first(&map);
        assert_eq!(file.location(3), location(1, 2));
        assert_eq!(file.location(6), location(1, 3));
    }

    #[test]
    fn several_files() {
        let mut map = SourceMap::new();
        let a = map.add_file("a", "abc");
        let b = map.add_file("b", "de\nf");
        assert_eq!(map[a].end(), 3);
        assert_eq!(map[b].start(), 4);

        let (file, at) = map.lookup(3).unwrap();
        assert_eq!((file.name(), at), ("a", location(1, 4)));
        let (file, at) = map.lookup(7).unwrap();
        assert_eq!((file.name(), at), ("b", location(2, 1)));
        assert!(map.lookup(100).is_none());

        let file = map.file(4).unwrap();
        assert_eq!(file.slice(Span::new(4, 6)), Some("de"));
        assert_eq!(file.slice(Span::new(0, 2)), None);
    }

    #[test]
    fn text_around_a_position() {
        let mut map = SourceMap::new();
        map.add_file("a", "x");
        let id = map.add_file("b", "ab cd");
        let file = &map[id];
        assert_eq!(file.text_before(file.start() + 2), "ab");
        assert_eq!(file.text_after(file.start() + 2), " cd");
    }
}
