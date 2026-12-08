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

//! Drawing diagnostics as text.
//!
//! The renderer always writes `anstyle` escape codes. Whether they reach the
//! terminal is up to the output stream (`anstream` strips them when they
//! shouldn't), so rendering doesn't depend on where the text goes.
//!
//! Under each source line is a grid of cells, one per display column. The
//! exception is a tab, which gets one cell and is copied into the rows below
//! it, so they line up at any tab width.

use std::collections::BTreeSet;
use std::fmt::{self, Write as _};
use std::iter;

use anstyle::{AnsiColor, Style};
use unicode_segmentation::UnicodeSegmentation;
use unicode_width::UnicodeWidthStr;

use super::{Child, Diagnostic, Label, Level, Suggestion, codes::Code};
use crate::source::{SourceFile, SourceMap, Span};

/// Which characters diagnostics are drawn with.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Charset {
    /// Box-drawing characters. Heavy lines mark primary labels and light lines
    /// secondary ones.
    #[default]
    Unicode,
    /// Plain ASCII, close to rustc's style, for terminals or fonts without
    /// box-drawing characters.
    Ascii,
}

/// The characters for one kind of label: primary or secondary.
struct Strokes {
    underline: &'static str,
    /// Where a hanging label's connector leaves the underline.
    tee: &'static str,
    vertical: &'static str,
    /// Before a hanging label's message, at the connector's column.
    hang: &'static str,
    /// The corners of a multi-line span's bracket, at its first and last line.
    top: &'static str,
    bottom: &'static str,
    horizontal: &'static str,
    /// Where a multi-line span's bracket meets its first or last character.
    end: &'static str,
}

/// Every character the renderer draws, apart from suggestion markers.
struct Glyphs {
    gutter: &'static str,
    /// Before the file name. Starts `header_indent` columns past the line
    /// numbers.
    header: &'static str,
    header_indent: usize,
    /// In the gutter, for lines left out between two shown lines.
    gap: &'static str,
    /// Whether a hanging label's message gets a row of connectors above it.
    spacer_row: bool,
    primary: Strokes,
    secondary: Strokes,
}

const UNICODE: Glyphs = Glyphs {
    gutter: "│",
    header: "┌─ ",
    header_indent: 1,
    gap: "┆",
    spacer_row: false,
    primary: Strokes {
        underline: "━",
        tee: "┳",
        vertical: "┃",
        hang: "┗━ ",
        top: "┏",
        bottom: "┗",
        horizontal: "━",
        end: "┛",
    },
    secondary: Strokes {
        underline: "─",
        tee: "┬",
        vertical: "│",
        hang: "└─ ",
        top: "┌",
        bottom: "└",
        horizontal: "─",
        end: "┘",
    },
};

const ASCII: Glyphs = Glyphs {
    gutter: "|",
    header: "--> ",
    header_indent: 0,
    gap: ":",
    spacer_row: true,
    primary: Strokes {
        underline: "^",
        tee: "^",
        vertical: "|",
        hang: "",
        top: " ",
        bottom: "|",
        horizontal: "_",
        end: "^",
    },
    secondary: Strokes {
        underline: "-",
        tee: "-",
        vertical: "|",
        hang: "",
        top: " ",
        bottom: "|",
        horizontal: "_",
        end: "-",
    },
};

/// The styles diagnostics are drawn in. The defaults use only the eight basic
/// ANSI colors, so they follow the terminal's theme.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Palette {
    pub error: Style,
    pub warning: Style,
    pub note: Style,
    pub help: Style,
    /// Line numbers, the gutter, and the file header.
    pub gutter: Style,
    /// Secondary labels. Primary labels take their diagnostic's level style.
    pub secondary: Style,
    /// The main message of a diagnostic.
    pub message: Style,
    /// Text a suggestion adds or replaces.
    pub addition: Style,
    /// Text a suggestion removes.
    pub removal: Style,
}

impl Default for Palette {
    fn default() -> Self {
        let bold = Style::new().bold();
        let bold_color = |color: AnsiColor| bold.fg_color(Some(color.into()));
        let color = |color: AnsiColor| Style::new().fg_color(Some(color.into()));
        Palette {
            error: bold_color(AnsiColor::Red),
            warning: bold_color(AnsiColor::Yellow),
            note: bold_color(AnsiColor::Green),
            help: bold_color(AnsiColor::Cyan),
            gutter: bold_color(AnsiColor::Blue),
            secondary: bold_color(AnsiColor::Blue),
            message: bold,
            addition: color(AnsiColor::Green),
            removal: color(AnsiColor::Red),
        }
    }
}

impl Palette {
    fn level(&self, level: Level) -> Style {
        match level {
            Level::Error => self.error,
            Level::Warning => self.warning,
            Level::Note => self.note,
            Level::Help => self.help,
        }
    }
}

/// Appends formatted text to `out`, without building a temporary `String`.
fn push_fmt(out: &mut String, args: fmt::Arguments) {
    out.write_fmt(args).expect("writing to a String can't fail");
}

/// Appends `count` spaces to `out`.
fn pad(out: &mut String, count: usize) {
    out.extend(iter::repeat_n(' ', count));
}

/// Appends `text` to `out` in `style`.
fn paint(out: &mut String, style: Style, text: &str) {
    if style == Style::new() {
        out.push_str(text);
    } else {
        push_fmt(
            out,
            format_args!("{}{text}{}", style.render(), style.render_reset()),
        );
    }
}

/// `message` with every line after the first indented by `indent` spaces, so
/// continuation lines line up under the first.
fn indent_lines(message: &str, indent: usize) -> String {
    message.replace('\n', &format!("\n{:indent$}", ""))
}

/// The number of columns needed to print `number`.
fn digits(number: usize) -> usize {
    number.to_string().len()
}

/// One line of text, with each grapheme's place in the cell grid.
struct LineLayout<'a> {
    /// 1-based.
    number: usize,
    text: &'a str,
    /// The offset of the line's first byte, in whatever space `unit_at` is
    /// given positions in.
    start: usize,
    /// Each grapheme's byte offset in `text`, and the cell it starts at.
    graphemes: Vec<(usize, usize)>,
    /// For each cell, whether it's a tab.
    tabs: Vec<bool>,
}

impl<'a> LineLayout<'a> {
    fn new(number: usize, text: &'a str, start: usize) -> Self {
        // A tab is one cell. Other graphemes get one per display column.
        let cells_of = |grapheme: &str| {
            if grapheme == "\t" {
                1
            } else {
                grapheme.width()
            }
        };
        let graphemes = text
            .grapheme_indices(true)
            .scan(0, |cell, (offset, grapheme)| {
                let first = *cell;
                *cell += cells_of(grapheme);
                Some((offset, first))
            })
            .collect();
        let tabs = text
            .graphemes(true)
            .flat_map(|grapheme| iter::repeat_n(grapheme == "\t", cells_of(grapheme)))
            .collect();
        LineLayout {
            number,
            text,
            start,
            graphemes,
            tabs,
        }
    }

    /// Line `number` of `file`.
    fn of_file(file: &'a SourceFile, number: usize) -> Self {
        let start = file.line_start(number).unwrap_or_else(|| file.end());
        Self::new(number, file.line_text(number), start)
    }

    /// The offset just past the line's last byte, not counting its line
    /// ending.
    fn end(&self) -> usize {
        self.start + self.text.len()
    }

    /// The cell the grapheme at `position` starts at. Past the end of the
    /// line, the cell just after it.
    fn cell_at(&self, position: usize) -> usize {
        let local = position.saturating_sub(self.start);
        self.graphemes
            .iter()
            .find(|&&(offset, _)| offset >= local)
            .map_or(self.tabs.len(), |&(_, cell)| cell)
    }

    /// The cells `span` covers on this line, at least one wide, so an empty
    /// span still gets a mark.
    fn cells(&self, span: Span) -> (usize, usize) {
        let start = self.cell_at(span.start);
        let end = self.cell_at(span.end.min(self.end()));
        (start, end.max(start + 1))
    }

    fn is_tab(&self, cell: usize) -> bool {
        self.tabs.get(cell).copied().unwrap_or(false)
    }
}

#[derive(Debug, Clone)]
struct Cell {
    text: String,
    style: Style,
}

/// One row of cells under a source line. Columns count from the start of the
/// margin, so source cells start at the margin's width.
#[derive(Debug, Clone, Default)]
struct Row {
    cells: Vec<Option<Cell>>,
}

impl Row {
    fn put(&mut self, column: usize, text: &str, style: Style) {
        if self.cells.len() <= column {
            self.cells.resize(column + 1, None);
        }
        self.cells[column] = Some(Cell {
            text: text.to_owned(),
            style,
        });
    }

    /// Writes the row. Blank cells over a tab in the source are tabs, and
    /// other blank cells are spaces. A cell with text wider than one column
    /// (a message) covers the columns after it. Trailing blanks are dropped
    /// unless `pad_to` asks for at least that many columns.
    fn write(&self, out: &mut String, layout: &LineLayout, margin: usize, pad_to: usize) {
        let used = self
            .cells
            .iter()
            .rposition(Option::is_some)
            .map_or(0, |last| last + 1)
            .max(pad_to);
        let mut column = 0;
        while column < used {
            if let Some(cell) = self.cells.get(column).and_then(Option::as_ref) {
                paint(out, cell.style, &cell.text);
                column += cell.text.width().max(1);
            } else {
                let in_source = column.checked_sub(margin);
                out.push(if in_source.is_some_and(|cell| layout.is_tab(cell)) {
                    '\t'
                } else {
                    ' '
                });
                column += 1;
            }
        }
    }
}

/// A label with the lines its span starts and ends on.
struct Placed<'a> {
    label: &'a Label,
    first_line: usize,
    last_line: usize,
}

impl Placed<'_> {
    fn is_multiline(&self) -> bool {
        self.first_line != self.last_line
    }

    /// True if this multi-line label's bracket passes beside `line`'s rows,
    /// which are below the first line's bracket corner and not below the last
    /// line's.
    fn spans_rows_of(&self, line: usize) -> bool {
        self.first_line < line && line <= self.last_line
    }
}

/// Draws diagnostics in a [`Charset`] and [`Palette`].
#[derive(Debug, Clone, Copy, Default)]
pub struct Emitter {
    charset: Charset,
    palette: Palette,
}

impl Emitter {
    /// An emitter drawing in `charset`, with the default palette.
    #[must_use]
    pub fn new(charset: Charset) -> Self {
        Emitter {
            charset,
            palette: Palette::default(),
        }
    }

    /// The same emitter, drawing in `palette`.
    #[must_use]
    pub fn with_palette(self, palette: Palette) -> Self {
        Emitter { palette, ..self }
    }

    fn glyphs(&self) -> &'static Glyphs {
        match self.charset {
            Charset::Unicode => &UNICODE,
            Charset::Ascii => &ASCII,
        }
    }

    fn strokes(&self, primary: bool) -> &'static Strokes {
        if primary {
            &self.glyphs().primary
        } else {
            &self.glyphs().secondary
        }
    }

    fn label_style(&self, primary: bool, level: Level) -> Style {
        if primary {
            self.palette.level(level)
        } else {
            self.palette.secondary
        }
    }

    /// The diagnostic as text, ending with a blank line. Spans are looked up
    /// in `map`; labels outside it are left out.
    #[must_use]
    pub fn render(&self, diagnostic: &Diagnostic, map: &SourceMap) -> String {
        let width = gutter_width(diagnostic, map);
        let mut out = String::new();

        self.title(
            &mut out,
            diagnostic.level,
            diagnostic.code,
            &diagnostic.message,
            self.palette.message,
        );
        let labels: Vec<&Label> = diagnostic.labels.iter().collect();
        self.snippets(&mut out, map, &labels, width, diagnostic.level);

        let (spanned, plain): (Vec<&Child>, Vec<&Child>) = diagnostic
            .children
            .iter()
            .partition(|child| child.span.is_some());
        if !plain.is_empty() && !labels.is_empty() {
            self.empty_row(&mut out, width);
        }
        for child in plain {
            self.plain_child(&mut out, child, width);
        }
        for child in spanned {
            self.spanned_child(&mut out, map, child, width);
        }
        for suggestion in &diagnostic.suggestions {
            self.suggestion(&mut out, map, suggestion, width);
        }

        out.push('\n');
        out
    }

    /// A one-line summary for after every diagnostic, such as `error:
    /// aborting due to 2 previous errors`. `None` if there were no errors.
    #[must_use]
    pub fn summary(&self, errors: usize) -> Option<String> {
        let message = match errors {
            0 => return None,
            1 => "aborting due to 1 previous error".to_owned(),
            n => format!("aborting due to {n} previous errors"),
        };
        let mut out = String::new();
        self.title(&mut out, Level::Error, None, &message, self.palette.message);
        Some(out)
    }

    /// `error[E0001]: message`, or `note: message` for a child.
    fn title(
        &self,
        out: &mut String,
        level: Level,
        code: Option<Code>,
        message: &str,
        message_style: Style,
    ) {
        let head = code.map_or_else(|| level.to_string(), |code| format!("{level}[{code}]"));
        paint(out, self.palette.level(level), &head);
        let indent = head.width() + 2;
        paint(
            out,
            message_style,
            &format!(": {}", indent_lines(message, indent)),
        );
        out.push('\n');
    }

    /// A gutter with nothing after it.
    fn empty_row(&self, out: &mut String, width: usize) {
        pad(out, width + 1);
        paint(out, self.palette.gutter, self.glyphs().gutter);
        out.push('\n');
    }

    /// The start of a row: a line number, or blanks, then the gutter.
    fn gutter(&self, out: &mut String, width: usize, number: Option<usize>) {
        match number {
            Some(number) => paint(out, self.palette.gutter, &format!("{number:>width$} ")),
            None => pad(out, width + 1),
        }
        paint(out, self.palette.gutter, self.glyphs().gutter);
        out.push(' ');
    }

    /// `= note: message`, for a child with no span.
    fn plain_child(&self, out: &mut String, child: &Child, width: usize) {
        pad(out, width + 1);
        paint(out, self.palette.gutter, "=");
        let head = format!("{}:", child.level);
        out.push(' ');
        paint(out, self.palette.message, &head);
        let indent = width + 3 + head.width() + 1;
        push_fmt(
            out,
            format_args!(" {}\n", indent_lines(&child.message, indent)),
        );
    }

    /// A child with a span: its own title and snippet.
    fn spanned_child(&self, out: &mut String, map: &SourceMap, child: &Child, width: usize) {
        let Some(span) = child.span else {
            return;
        };
        self.title(out, child.level, None, &child.message, Style::new());
        let label = Label {
            span,
            message: None,
            primary: true,
        };
        self.snippets(out, map, &[&label], width, child.level);
    }

    /// The labels' snippets, one per file. The file with the first primary
    /// label comes first.
    fn snippets(
        &self,
        out: &mut String,
        map: &SourceMap,
        labels: &[&Label],
        width: usize,
        level: Level,
    ) {
        let mut groups: Vec<(&SourceFile, Vec<&Label>)> = Vec::new();
        for &label in labels {
            let Some(file) = map.file(label.span.start) else {
                continue;
            };
            match groups
                .iter_mut()
                .find(|(other, _)| other.start() == file.start())
            {
                Some((_, group)) => group.push(label),
                None => groups.push((file, vec![label])),
            }
        }
        groups.sort_by_key(|(_, group)| !group.iter().any(|label| label.primary));
        for (file, group) in groups {
            self.snippet(out, file, &group, width, level);
        }
    }

    /// The labels in one file: a header naming the file, then each line with
    /// a label, with its marks below it.
    fn snippet(
        &self,
        out: &mut String,
        file: &SourceFile,
        labels: &[&Label],
        width: usize,
        level: Level,
    ) {
        let placed: Vec<Placed> = labels
            .iter()
            .map(|&label| {
                let last = if label.span.is_empty() {
                    label.span.start
                } else {
                    label.span.end - 1
                };
                Placed {
                    label,
                    first_line: file.location(label.span.start).line,
                    last_line: file.location(last).line,
                }
            })
            .collect();
        // Outer brackets, which start first, get the leftmost margin columns.
        let mut multiline: Vec<&Placed> = placed.iter().filter(|p| p.is_multiline()).collect();
        multiline.sort_by_key(|p| p.label.span.start);
        let margin = if multiline.is_empty() {
            0
        } else {
            multiline.len() + 1
        };

        let anchor = labels
            .iter()
            .find(|label| label.primary)
            .or(labels.first())
            .map_or(file.start(), |label| label.span.start);
        let at = file.location(anchor);
        pad(out, width + self.glyphs().header_indent);
        paint(out, self.palette.gutter, self.glyphs().header);
        push_fmt(
            out,
            format_args!("{}:{}:{}\n", file.name(), at.line, at.column),
        );
        self.empty_row(out, width);

        let lines: BTreeSet<usize> = placed
            .iter()
            .flat_map(|p| [p.first_line, p.last_line])
            .collect();
        let context = Context {
            file,
            width,
            margin,
            level,
            multiline: &multiline,
        };
        let mut previous: Option<usize> = None;
        for &line in &lines {
            match previous {
                // A single hidden line takes no more room than a gap marker.
                Some(previous) if line == previous + 2 => {
                    self.source_row(out, &context, &LineLayout::of_file(file, previous + 1));
                }
                Some(previous) if line > previous + 2 => self.gap_row(out, &context, line),
                _ => {}
            }
            let singles: Vec<&Placed> = placed
                .iter()
                .filter(|p| !p.is_multiline() && p.first_line == line)
                .collect();
            self.line_block(out, &context, line, &singles);
            previous = Some(line);
        }
    }

    /// The row marking lines left out of a snippet.
    fn gap_row(&self, out: &mut String, context: &Context, next_line: usize) {
        pad(out, context.width + 1);
        paint(out, self.palette.gutter, self.glyphs().gap);
        let margin = self.margin_row(context, |p| {
            p.first_line < next_line && next_line <= p.last_line
        });
        let mut text = String::new();
        margin.write(&mut text, &LineLayout::new(0, "", 0), context.margin, 0);
        if !text.trim().is_empty() {
            out.push(' ');
            out.push_str(text.trim_end());
        }
        out.push('\n');
    }

    /// A row with each active multi-line label's bracket in the margin.
    fn margin_row(&self, context: &Context, active: impl Fn(&Placed) -> bool) -> Row {
        let mut row = Row::default();
        for (column, p) in context.multiline.iter().enumerate() {
            if active(p) {
                let style = self.label_style(p.label.primary, context.level);
                row.put(column, self.strokes(p.label.primary).vertical, style);
            }
        }
        row
    }

    /// A source line, with brackets in the margin beside it.
    fn source_row(&self, out: &mut String, context: &Context, layout: &LineLayout) {
        self.gutter(out, context.width, Some(layout.number));
        let margin = self.margin_row(context, |p| p.spans_rows_of(layout.number));
        margin.write(out, layout, context.margin, context.margin);
        out.push_str(layout.text);
        // Don't leave a trailing space when the line is empty.
        let trimmed = out.trim_end_matches(' ').len();
        out.truncate(trimmed);
        out.push('\n');
    }

    /// A row of marks under a source line.
    fn mark_row(&self, out: &mut String, context: &Context, layout: &LineLayout, row: &Row) {
        let mut text = String::new();
        row.write(&mut text, layout, context.margin, 0);
        if text.is_empty() {
            self.empty_row(out, context.width);
        } else {
            self.gutter(out, context.width, None);
            out.push_str(&text);
            out.push('\n');
        }
    }

    /// A source line, then the marks for every label on it: single-line
    /// labels, then the ends and starts of multi-line ones.
    fn line_block(&self, out: &mut String, context: &Context, line: usize, singles: &[&Placed]) {
        let layout = LineLayout::of_file(context.file, line);
        self.source_row(out, context, &layout);

        for mut row in self.single_rows(context, &layout, singles) {
            let margin = self.margin_row(context, |p| p.spans_rows_of(line));
            row.cells.splice(
                ..margin.cells.len().min(row.cells.len()),
                margin.cells.iter().cloned(),
            );
            self.mark_row(out, context, &layout, &row);
        }

        let multiline = context.multiline;
        for (index, p) in multiline.iter().enumerate() {
            if p.last_line == line {
                let mut row = self.margin_row(context, |other| {
                    let other_index = position_of(multiline, other);
                    other.first_line < line
                        && (other.last_line > line
                            || (other.last_line == line && other_index > index))
                });
                self.bracket_end(&mut row, context, &layout, index, p);
                self.mark_row(out, context, &layout, &row);
            }
        }
        for (index, p) in multiline.iter().enumerate() {
            if p.first_line == line {
                let mut row = self.margin_row(context, |other| {
                    let other_index = position_of(multiline, other);
                    (other.first_line < line && other.last_line > line)
                        || (other.first_line == line && other_index < index)
                });
                self.bracket_start(&mut row, context, &layout, index, p);
                self.mark_row(out, context, &layout, &row);
            }
        }
    }

    /// The top of a multi-line label's bracket: from its margin column across
    /// to the span's first character.
    fn bracket_start(
        &self,
        row: &mut Row,
        context: &Context,
        layout: &LineLayout,
        column: usize,
        p: &Placed,
    ) {
        let strokes = self.strokes(p.label.primary);
        let style = self.label_style(p.label.primary, context.level);
        let target = context.margin + layout.cell_at(p.label.span.start);
        row.put(column, strokes.top, style);
        for between in column + 1..target {
            row.put(between, strokes.horizontal, style);
        }
        row.put(target, strokes.end, style);
    }

    /// The bottom of a multi-line label's bracket: from its margin column
    /// across to the span's last character, then the label's message.
    fn bracket_end(
        &self,
        row: &mut Row,
        context: &Context,
        layout: &LineLayout,
        column: usize,
        p: &Placed,
    ) {
        let strokes = self.strokes(p.label.primary);
        let style = self.label_style(p.label.primary, context.level);
        let last = layout
            .cell_at(p.label.span.end.min(layout.end()))
            .saturating_sub(1);
        let target = context.margin + last;
        row.put(column, strokes.bottom, style);
        for between in column + 1..target {
            row.put(between, strokes.horizontal, style);
        }
        row.put(target, strokes.end, style);
        if let Some(message) = &p.label.message {
            row.put(target + 2, message, style);
        }
    }

    /// The rows of marks for labels that start and end on one line.
    ///
    /// Every label is underlined in the first row, secondary ones first so
    /// primary ones win where they overlap. If the rightmost label reaches
    /// past every other, its message goes right after its underline. The other
    /// messages hang below on connectors, rightmost first, each a row lower.
    fn single_rows(&self, context: &Context, layout: &LineLayout, singles: &[&Placed]) -> Vec<Row> {
        if singles.is_empty() {
            return Vec::new();
        }
        let margin = context.margin;
        let mut marks: Vec<(usize, usize, &Label)> = singles
            .iter()
            .map(|p| {
                let (start, end) = layout.cells(p.label.span);
                (start, end, p.label)
            })
            .collect();

        let mut rows = vec![Row::default()];
        marks.sort_by_key(|&(_, _, label)| label.primary);
        for &(start, end, label) in &marks {
            let style = self.label_style(label.primary, context.level);
            for cell in start..end {
                rows[0].put(margin + cell, self.strokes(label.primary).underline, style);
            }
        }

        let rightmost_end = marks.iter().map(|&(_, end, _)| end).max().unwrap_or(0);
        let mut messages: Vec<(usize, usize, &Label, &str)> = marks
            .iter()
            .filter_map(|&(start, end, label)| {
                label
                    .message
                    .as_deref()
                    .map(|message| (start, end, label, message))
            })
            .collect();
        // Rightmost first, and a primary label first among ones that start
        // together.
        messages.sort_by_key(|&(start, _, label, _)| (start, label.primary));
        messages.reverse();

        let hanging = match messages.first() {
            Some(&(_, end, label, message)) if end >= rightmost_end => {
                let style = self.label_style(label.primary, context.level);
                rows[0].put(margin + end + 1, message, style);
                &messages[1..]
            }
            _ => &messages[..],
        };

        let glyphs = self.glyphs();
        for (k, &(start, _, label, message)) in hanging.iter().enumerate() {
            let strokes = self.strokes(label.primary);
            let style = self.label_style(label.primary, context.level);
            let message_row = if glyphs.spacer_row { 2 + 2 * k } else { 1 + k };
            if rows.len() <= message_row {
                rows.resize(message_row + 1, Row::default());
            }
            let column = margin + start;
            rows[0].put(column, strokes.tee, style);
            for row in &mut rows[1..message_row] {
                row.put(column, strokes.vertical, style);
            }
            if !strokes.hang.is_empty() {
                rows[message_row].put(column, strokes.hang, style);
            }
            rows[message_row].put(column + strokes.hang.width(), message, style);
        }
        rows
    }

    /// `help: message`, then the edited line, with its changes marked.
    fn suggestion(&self, out: &mut String, map: &SourceMap, suggestion: &Suggestion, width: usize) {
        self.title(out, Level::Help, None, &suggestion.message, Style::new());

        let mut edits: Vec<_> = suggestion.edits.iter().collect();
        edits.sort_by_key(|edit| edit.span.start);
        let Some(first) = edits.first() else {
            return;
        };
        let Some(file) = map.file(first.span.start) else {
            return;
        };
        let original = LineLayout::of_file(file, file.location(first.span.start).line);
        // Only edits within one line are drawn. Others get just the title.
        let fits = edits.iter().all(|edit| {
            original.start <= edit.span.start
                && edit.span.end <= original.end()
                && !edit.replacement.contains('\n')
        });
        if !fits {
            return;
        }

        self.empty_row(out, width);
        let context = Context {
            file,
            width,
            margin: 0,
            level: Level::Help,
            multiline: &[],
        };
        let mut row = Row::default();
        if edits.iter().all(|edit| edit.replacement.is_empty()) {
            // Only deletions: show the original line, with what goes marked.
            for edit in &edits {
                let (start, end) = original.cells(edit.span);
                for cell in start..end {
                    row.put(cell, "-", self.palette.removal);
                }
            }
            self.source_row(out, &context, &original);
            self.mark_row(out, &context, &original, &row);
            return;
        }

        let mut text = String::new();
        let mut changes = Vec::new();
        let mut cursor = original.start;
        for edit in &edits {
            text.push_str(
                file.slice(Span::new(cursor, edit.span.start))
                    .unwrap_or_default(),
            );
            let start = text.len();
            text.push_str(&edit.replacement);
            let marker = if edit.span.is_empty() { "+" } else { "~" };
            changes.push((Span::new(start, text.len()), marker));
            cursor = edit.span.end;
        }
        text.push_str(
            file.slice(Span::new(cursor, original.end()))
                .unwrap_or_default(),
        );

        let edited = LineLayout::new(original.number, &text, 0);
        for (span, marker) in changes.into_iter().filter(|(span, _)| !span.is_empty()) {
            let (start, end) = edited.cells(span);
            for cell in start..end {
                row.put(cell, marker, self.palette.addition);
            }
        }
        self.source_row(out, &context, &edited);
        self.mark_row(out, &context, &edited, &row);
    }
}

/// What every row of one snippet shares.
struct Context<'a> {
    file: &'a SourceFile,
    /// The width of the line numbers.
    width: usize,
    /// The number of columns before the source text, for multi-line brackets.
    margin: usize,
    level: Level,
    /// The multi-line labels, in margin-column order.
    multiline: &'a [&'a Placed<'a>],
}

/// The index of `target` in `list`, compared by address, or `usize::MAX` if
/// it isn't there.
fn position_of(list: &[&Placed], target: &Placed) -> usize {
    list.iter()
        .position(|p| std::ptr::eq(*p, target))
        .unwrap_or(usize::MAX)
}

/// The width of the widest line number any part of `diagnostic` shows.
fn gutter_width(diagnostic: &Diagnostic, map: &SourceMap) -> usize {
    let label_positions = diagnostic.labels.iter().flat_map(|label| {
        [
            label.span.start,
            label.span.end.saturating_sub(1).max(label.span.start),
        ]
    });
    let child_positions = diagnostic
        .children
        .iter()
        .filter_map(|child| child.span.map(|span| span.start));
    let suggestion_positions = diagnostic
        .suggestions
        .iter()
        .flat_map(|suggestion| suggestion.edits.iter().map(|edit| edit.span.start));
    label_positions
        .chain(child_positions)
        .chain(suggestion_positions)
        .filter_map(|position| map.lookup(position))
        .map(|(_, at)| digits(at.line))
        .max()
        .unwrap_or(1)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::Diagnostic;

    /// A source map with one file, `test.gr`, holding `source`.
    fn map_of(source: &str) -> SourceMap {
        let mut map = SourceMap::new();
        map.add_file("test.gr", source);
        map
    }

    /// The span of the `n`th (0-based) occurrence of `needle` in the map's
    /// only file.
    fn find(map: &SourceMap, needle: &str, n: usize) -> Span {
        let file = map.file(0).expect("the map has a file");
        let (offset, _) = file
            .text()
            .match_indices(needle)
            .nth(n)
            .expect("needle should occur");
        Span::new(file.start() + offset, file.start() + offset + needle.len())
    }

    fn plain(emitter: Emitter, diagnostic: &Diagnostic, map: &SourceMap) -> String {
        anstream::adapter::strip_str(&emitter.render(diagnostic, map)).to_string()
    }

    fn unicode(diagnostic: &Diagnostic, map: &SourceMap) -> String {
        plain(Emitter::new(Charset::Unicode), diagnostic, map)
    }

    fn ascii(diagnostic: &Diagnostic, map: &SourceMap) -> String {
        plain(Emitter::new(Charset::Ascii), diagnostic, map)
    }

    #[test]
    fn one_label() {
        let map = map_of("let x = $\n");
        let diagnostic = Diagnostic::error("unexpected `$`").primary(find(&map, "$", 0), "here");
        assert_eq!(
            unicode(&diagnostic, &map),
            "\
error: unexpected `$`
  ┌─ test.gr:1:9
  │
1 │ let x = $
  │         ━ here

"
        );
        assert_eq!(
            ascii(&diagnostic, &map),
            "\
error: unexpected `$`
 --> test.gr:1:9
  |
1 | let x = $
  |         ^ here

"
        );
    }

    #[test]
    fn hanging_label() {
        let map = map_of("fn f(a: Int {\n");
        let diagnostic = Diagnostic::error("unclosed delimiter")
            .primary(find(&map, "{", 0), "expected `,` or `)`")
            .secondary(find(&map, "(", 0), "unclosed `(` opened here");
        assert_eq!(
            unicode(&diagnostic, &map),
            "\
error: unclosed delimiter
  ┌─ test.gr:1:13
  │
1 │ fn f(a: Int {
  │     ┬       ━ expected `,` or `)`
  │     └─ unclosed `(` opened here

"
        );
        assert_eq!(
            ascii(&diagnostic, &map),
            "\
error: unclosed delimiter
 --> test.gr:1:13
  |
1 | fn f(a: Int {
  |     -       ^ expected `,` or `)`
  |     |
  |     unclosed `(` opened here

"
        );
    }

    #[test]
    fn several_hanging_labels() {
        let map = map_of("a b c d\n");
        let diagnostic = Diagnostic::error("x")
            .secondary(find(&map, "a", 0), "first")
            .secondary(find(&map, "b", 0), "second")
            .primary(find(&map, "d", 0), "last");
        assert_eq!(
            unicode(&diagnostic, &map),
            "\
error: x
  ┌─ test.gr:1:7
  │
1 │ a b c d
  │ ┬ ┬   ━ last
  │ │ └─ second
  │ └─ first

"
        );
    }

    #[test]
    fn labels_on_several_lines_with_gaps() {
        let map = map_of("a\nb\nc\nd\ne\nf\n");
        let diagnostic = Diagnostic::error("x")
            .primary(find(&map, "a", 0), "one")
            .secondary(find(&map, "c", 0), "three")
            .secondary(find(&map, "f", 0), "six");
        assert_eq!(
            unicode(&diagnostic, &map),
            "\
error: x
  ┌─ test.gr:1:1
  │
1 │ a
  │ ━ one
2 │ b
3 │ c
  │ ─ three
  ┆
6 │ f
  │ ─ six

"
        );
    }

    #[test]
    fn gutter_fits_the_widest_line_number() {
        let map = map_of(&format!("{}x = $\n", "\n".repeat(9)));
        let diagnostic = Diagnostic::error("e").at(find(&map, "$", 0));
        assert_eq!(
            unicode(&diagnostic, &map),
            "\
error: e
   ┌─ test.gr:10:5
   │
10 │ x = $
   │     ━

"
        );
    }

    #[test]
    fn marks_account_for_grapheme_width_and_tabs() {
        // Two columns wide on screen.
        let map = map_of("漢字$");
        let diagnostic = Diagnostic::error("e").at(find(&map, "$", 0));
        assert!(unicode(&diagnostic, &map).contains("1 │ 漢字$\n  │     ━\n"));
        // One grapheme, two chars, one column wide.
        let map = map_of("x\u{301}$");
        let diagnostic = Diagnostic::error("e").at(find(&map, "$", 0));
        assert!(unicode(&diagnostic, &map).contains("  │  ━\n"));
        // A tab is copied to the marks below it.
        let map = map_of("\ta $");
        let diagnostic = Diagnostic::error("e").at(find(&map, "$", 0));
        assert!(unicode(&diagnostic, &map).contains("1 │ \ta $\n  │ \t  ━\n"));
    }

    #[test]
    fn empty_span_at_end_of_line() {
        let map = map_of("fn f(\n");
        let diagnostic = Diagnostic::error("e").primary(Span::empty_at(5), "expected `)`");
        assert!(unicode(&diagnostic, &map).contains("1 │ fn f(\n  │      ━ expected `)`\n"));
    }

    #[test]
    fn overlapping_labels() {
        let map = map_of("abcdef\n");
        let diagnostic = Diagnostic::error("x")
            .secondary(Span::new(0, 6), "all")
            .primary(Span::new(2, 4), "middle");
        assert_eq!(
            unicode(&diagnostic, &map),
            "\
error: x
  ┌─ test.gr:1:3
  │
1 │ abcdef
  │ ┬─┳━──
  │ │ ┗━ middle
  │ └─ all

"
        );
    }

    #[test]
    fn multiline_label() {
        let map = map_of("fn f() {\n    x\n}\n");
        // From the `{` through the `}`.
        let diagnostic = Diagnostic::error("x").primary(Span::new(7, 16), "this body");
        assert_eq!(
            unicode(&diagnostic, &map),
            "\
error: x
  ┌─ test.gr:1:8
  │
1 │   fn f() {
  │ ┏━━━━━━━━┛
2 │ ┃     x
3 │ ┃ }
  │ ┗━┛ this body

"
        );
        assert_eq!(
            ascii(&diagnostic, &map),
            "\
error: x
 --> test.gr:1:8
  |
1 |   fn f() {
  |  ________^
2 | |     x
3 | | }
  | |_^ this body

"
        );
    }

    #[test]
    fn multiline_label_with_hidden_lines() {
        let map = map_of("fn f() {\n    x\n    y\n}\n");
        let diagnostic = Diagnostic::error("x").primary(Span::new(7, 22), "this body");
        assert_eq!(
            unicode(&diagnostic, &map),
            "\
error: x
  ┌─ test.gr:1:8
  │
1 │   fn f() {
  │ ┏━━━━━━━━┛
  ┆ ┃
4 │ ┃ }
  │ ┗━┛ this body

"
        );
    }

    #[test]
    fn nested_multiline_labels() {
        let map = map_of("a {\n  b (\n  )\n}\n");
        // From `{` through `}`, and from `(` through `)`.
        let outer = Span::new(2, 15);
        let inner = Span::new(8, 13);
        let diagnostic = Diagnostic::error("x")
            .secondary(outer, "outer")
            .primary(inner, "inner");
        assert_eq!(
            unicode(&diagnostic, &map),
            "\
error: x
  ┌─ test.gr:2:5
  │
1 │    a {
  │ ┌────┘
2 │ │    b (
  │ │┏━━━━━┛
3 │ │┃   )
  │ │┗━━━┛ inner
4 │ │  }
  │ └──┘ outer

"
        );
    }

    #[test]
    fn notes_help_and_suggestions() {
        let map = map_of("f(a, b,)\n");
        let comma = find(&map, ",", 1);
        let diagnostic = Diagnostic::error("trailing separator")
            .at(comma)
            .note("lists here can't end with a separator")
            .suggest("remove it", comma, "");
        assert_eq!(
            unicode(&diagnostic, &map),
            "\
error: trailing separator
  ┌─ test.gr:1:7
  │
1 │ f(a, b,)
  │       ━
  │
  = note: lists here can't end with a separator
help: remove it
  │
1 │ f(a, b,)
  │       -

"
        );
    }

    #[test]
    fn insertion_suggestion() {
        let map = map_of("x=-1\n");
        let diagnostic = Diagnostic::error("e").at(Span::new(1, 3)).suggest_edits(
            "add spaces",
            vec![
                crate::diagnostic::Edit {
                    span: Span::empty_at(1),
                    replacement: " ".to_owned(),
                },
                crate::diagnostic::Edit {
                    span: Span::empty_at(2),
                    replacement: " ".to_owned(),
                },
            ],
        );
        assert!(
            unicode(&diagnostic, &map).ends_with("help: add spaces\n  │\n1 │ x = -1\n  │  + +\n\n")
        );
    }

    #[test]
    fn spanned_note() {
        let map = map_of("a\nb\n");
        let diagnostic = Diagnostic::error("e")
            .at(find(&map, "b", 0))
            .span_note(find(&map, "a", 0), "declared here");
        assert!(
            unicode(&diagnostic, &map)
                .ends_with("note: declared here\n  ┌─ test.gr:1:1\n  │\n1 │ a\n  │ ━\n\n")
        );
    }

    #[test]
    fn styles_are_reset() {
        let map = map_of("$\n");
        let diagnostic = Diagnostic::error("e").primary(find(&map, "$", 0), "here");
        let styled = Emitter::new(Charset::Unicode).render(&diagnostic, &map);
        let red = Palette::default().error;
        assert!(styled.starts_with(&format!("{}error{}", red.render(), red.render_reset())));
        // A style never runs on past the end of its line: on every line with
        // escape codes, the last one is a reset.
        let reset = red.render_reset().to_string();
        for line in styled.lines().filter(|line| line.contains('\x1b')) {
            let last = line.rfind('\x1b').expect("the line has an escape");
            assert!(
                line[last..].starts_with(&reset),
                "style left open in {line:?}"
            );
        }
    }

    #[test]
    fn summary() {
        let emitter = Emitter::new(Charset::Unicode);
        let strip = |text: String| anstream::adapter::strip_str(&text).to_string();
        assert_eq!(emitter.summary(0), None);
        assert_eq!(
            emitter.summary(1).map(strip),
            Some("error: aborting due to 1 previous error\n".to_owned())
        );
        assert_eq!(
            emitter.summary(3).map(strip),
            Some("error: aborting due to 3 previous errors\n".to_owned())
        );
    }
}
