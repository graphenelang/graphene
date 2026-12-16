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

use std::borrow::Cow;
use std::env;
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use bumpalo::Bump;
use clap::{Parser, ValueEnum};
use nu_ansi_term::Style;
use reedline::{
    Color, ColumnarMenu, Emacs, FileBackedHistory, HISTORY_SIZE, Highlighter, History, KeyCode,
    KeyModifiers, Keybindings, MenuBuilder, Prompt, PromptEditMode, PromptHistorySearch, Reedline,
    ReedlineEvent, ReedlineMenu, Signal, StyledText, ValidationResult, Validator,
    default_emacs_keybindings,
};
use unicode_normalization::UnicodeNormalization;

use graphene::diagnostic::Diagnostic;
use graphene::diagnostic::codes::Code;
use graphene::diagnostic::render::{Charset, Emitter};
use graphene::repl::completion::SymbolCompleter;
use graphene::repl::needs_more_input;
use graphene::source::{FileId, SourceMap, Span};
use graphene::symbol::Symbol;
use graphene::token::{Token, TokenType};

#[derive(Parser)]
#[command(version, about, long_about = None)]
struct Cli {
    /// The file to compile. Without one, starts an interactive session.
    file: Option<PathBuf>,

    /// When to color diagnostics. `auto` colors them on a terminal, unless
    /// `NO_COLOR` is set or `TERM` is `dumb`.
    #[arg(long, value_enum, default_value_t = ColorWhen::Auto)]
    color: ColorWhen,

    /// Which characters to draw diagnostics with. `auto` uses box drawing,
    /// unless the locale isn't UTF-8 or this is the Linux console.
    #[arg(long, value_enum, default_value_t = CharsetChoice::Auto)]
    charset: CharsetChoice,

    /// Print the explanation of an error code, such as E0001, and exit.
    #[arg(long, value_name = "CODE", conflicts_with = "file")]
    explain: Option<String>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
enum ColorWhen {
    Auto,
    Always,
    Never,
}

impl From<ColorWhen> for anstream::ColorChoice {
    fn from(when: ColorWhen) -> Self {
        match when {
            ColorWhen::Auto => anstream::ColorChoice::Auto,
            ColorWhen::Always => anstream::ColorChoice::Always,
            ColorWhen::Never => anstream::ColorChoice::Never,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
enum CharsetChoice {
    Auto,
    Unicode,
    Ascii,
}

impl CharsetChoice {
    fn resolve(self) -> Charset {
        match self {
            CharsetChoice::Unicode => Charset::Unicode,
            CharsetChoice::Ascii => Charset::Ascii,
            CharsetChoice::Auto => detect_charset(),
        }
    }
}

/// Box drawing, unless the environment suggests it won't display: a locale
/// that's set but isn't UTF-8, or the Linux console, whose font often lacks
/// the heavy lines.
fn detect_charset() -> Charset {
    // The first of these that's set decides the character encoding.
    let locale = ["LC_ALL", "LC_CTYPE", "LANG"]
        .into_iter()
        .find_map(|name| env::var(name).ok().filter(|value| !value.is_empty()));
    let utf8 = locale.is_none_or(|locale| {
        let locale = locale.to_ascii_lowercase();
        locale.contains("utf-8") || locale.contains("utf8")
    });
    let linux_console = env::var("TERM").is_ok_and(|term| term == "linux");
    if utf8 && !linux_console {
        Charset::Unicode
    } else {
        Charset::Ascii
    }
}

/// Writes rendered diagnostics to stderr. `anstream` strips the color codes
/// if they shouldn't be shown, and translates them on old Windows consoles.
fn report(text: &str) {
    anstream::eprint!("{text}");
}

/// Lexes and parses the file `id`, printing its tokens and syntax tree, or
/// its diagnostics. Returns the number of errors.
///
/// With `implicit_function`, the file is parsed as the body of a function of
/// that name, as a REPL entry is. Otherwise it's parsed as a whole program.
fn build(map: &SourceMap, id: FileId, implicit_function: Option<&str>, emitter: &Emitter) -> usize {
    let file = &map[id];
    // The function's name isn't in the source, so its token sits, empty, at
    // the start of the file.
    let function_name = implicit_function.map(|name| {
        Token::new(
            TokenType::Name,
            Symbol::intern(name),
            Span::empty_at(file.start()),
        )
    });
    // Holds the tokens and syntax tree, freed when this returns. A REPL entry
    // gets a fresh arena too, since nothing it builds is used by a later one
    // yet.
    let arena = Bump::new();
    let errors = match graphene::lexer::Lexer::new(file, &arena).tokenize() {
        Err(errors) => errors,
        Ok(tokens) => {
            println!("tokens: {tokens:?}");
            let parser = graphene::parser::Parser::new(file, tokens, &arena);
            let result = match &function_name {
                Some(name) => parser.parse_body(name),
                None => parser.parse(),
            };
            match result {
                Ok(program) => {
                    println!("program: {program:#?}");
                    Vec::new()
                }
                Err(errors) => errors,
            }
        }
    };
    let rendered: String = errors
        .iter()
        .map(|error| emitter.render(error, map))
        .collect();
    report(&rendered);
    errors.len()
}

/// Compiles the file at `path`.
fn build_file(path: &Path, emitter: &Emitter) -> ExitCode {
    let mut map = SourceMap::new();
    let source = match std::fs::read_to_string(path) {
        Ok(source) => source,
        Err(err) => {
            let message = format!("couldn't read `{}`: {err}", path.display());
            report(&emitter.render(&Diagnostic::error(message), &map));
            return ExitCode::FAILURE;
        }
    };
    let id = map.add_file(path.display().to_string(), source.nfc().collect::<String>());

    let errors = build(&map, id, None, emitter);
    match emitter.summary(errors) {
        Some(summary) => {
            report(&summary);
            ExitCode::FAILURE
        }
        None => ExitCode::SUCCESS,
    }
}

/// Decides when the REPL submits an entry. Pressing Enter while a `(`, `{`,
/// or string literal is still open starts a new line of the same entry
/// instead.
struct EntryValidator;

impl Validator for EntryValidator {
    fn validate(&self, line: &str) -> ValidationResult {
        if needs_more_input(line) {
            ValidationResult::Incomplete
        } else {
            ValidationResult::Complete
        }
    }
}

/// Draws entries as typed, in the terminal's default color. Reedline's own
/// default highlighter paints all text white, which is hard to read on a
/// light background.
struct PlainHighlighter;

impl Highlighter for PlainHighlighter {
    fn highlight(&self, line: &str, _cursor: usize) -> StyledText {
        let mut text = StyledText::new();
        text.push((Style::default(), line.to_owned()));
        text
    }
}

/// The REPL's prompt: `>> ` before an entry's first line and `.. ` before
/// each line after it, in the terminal's default color.
struct EntryPrompt;

impl Prompt for EntryPrompt {
    fn render_prompt_left(&self) -> Cow<'_, str> {
        Cow::Borrowed("")
    }

    fn render_prompt_right(&self) -> Cow<'_, str> {
        Cow::Borrowed("")
    }

    // The same in every edit mode, so vi mode shows no mode marker.
    fn render_prompt_indicator(&self, _prompt_mode: PromptEditMode) -> Cow<'_, str> {
        Cow::Borrowed(">> ")
    }

    fn render_prompt_multiline_indicator(&self) -> Cow<'_, str> {
        Cow::Borrowed(".. ")
    }

    fn render_prompt_history_search_indicator(
        &self,
        history_search: PromptHistorySearch,
    ) -> Cow<'_, str> {
        Cow::Owned(format!("(search: {}) ", history_search.term))
    }

    fn get_prompt_color(&self) -> Color {
        Color::Default
    }

    fn get_prompt_multiline_color(&self) -> Color {
        Color::Default
    }

    fn get_indicator_color(&self) -> Color {
        Color::Default
    }

    fn get_prompt_right_color(&self) -> Color {
        Color::Default
    }
}

/// Where the REPL keeps its history: `$XDG_STATE_HOME/graphene/history`, or
/// `~/.local/state/graphene/history` when that isn't set. `None` if neither
/// directory is known.
fn history_path() -> Option<PathBuf> {
    // The XDG spec says to ignore a relative path.
    let absolute = |name| {
        env::var_os(name)
            .map(PathBuf::from)
            .filter(|path| path.is_absolute())
    };
    let state_home = absolute("XDG_STATE_HOME")
        .or_else(|| absolute("HOME").map(|home| home.join(".local/state")))?;
    Some(state_home.join("graphene/history"))
}

/// The REPL's history, kept in the file from [`history_path`]. If that file
/// can't be used, warns and keeps history for this session only.
fn open_history(emitter: &Emitter) -> Box<dyn History> {
    let file_history = history_path()
        .ok_or_else(|| "neither `XDG_STATE_HOME` nor `HOME` is set".to_owned())
        .and_then(|path| {
            FileBackedHistory::with_file(HISTORY_SIZE, path.clone())
                .map_err(|err| format!("couldn't open `{}`: {err}", path.display()))
        });
    match file_history {
        Ok(history) => Box::new(history),
        Err(reason) => {
            let message = format!("history won't be saved: {reason}");
            report(&emitter.render(&Diagnostic::warning(message), &SourceMap::new()));
            Box::new(FileBackedHistory::default())
        }
    }
}

/// The name of the REPL's completion menu, which key bindings refer to it by.
const COMPLETION_MENU: &str = "completion_menu";

/// Emacs-style key bindings, with Tab opening the completion menu or moving
/// to its next item, and Shift-Tab moving to its previous item.
fn key_bindings() -> Keybindings {
    let mut bindings = default_emacs_keybindings();
    bindings.add_binding(
        KeyModifiers::NONE,
        KeyCode::Tab,
        ReedlineEvent::UntilFound(vec![
            ReedlineEvent::Menu(COMPLETION_MENU.to_owned()),
            ReedlineEvent::MenuNext,
        ]),
    );
    bindings.add_binding(
        KeyModifiers::SHIFT,
        KeyCode::BackTab,
        ReedlineEvent::MenuPrevious,
    );
    bindings
}

/// Reads entries and compiles each. An entry may span several lines, and is
/// parsed as the body of an implicit function. Every entry becomes a file of
/// its own in one source map, named `<repl:N>`, and its function gets the
/// same name, which no identifier can spell.
///
/// History is written to its file after each entry, so it survives a crash,
/// and a session started later sees it.
///
/// Tab completes a backslash name or `\u{…}` before the cursor, opening a
/// menu when there's more than one match, and types a tab otherwise.
/// Ctrl-C discards the entry being typed, and Ctrl-D ends the session.
fn repl(emitter: &Emitter) -> ExitCode {
    // Nothing is colored yet, but highlighting will be, and should follow
    // `--color` as diagnostics do.
    let colors = anstream::AutoStream::choice(&std::io::stdout()) != anstream::ColorChoice::Never;
    // The marker stands in for the prompt while the menu is open.
    let completion_menu = ColumnarMenu::default()
        .with_name(COMPLETION_MENU)
        .with_marker(">> ");
    // Quick completions accept a lone suggestion without showing the menu.
    // Partial completions stay off: they'd extend the common start of the
    // suggested characters, not of their names.
    let mut editor = Reedline::create()
        .with_history(open_history(emitter))
        .with_validator(Box::new(EntryValidator))
        .with_highlighter(Box::new(PlainHighlighter))
        .with_completer(Box::new(SymbolCompleter))
        .with_menu(ReedlineMenu::EngineCompleter(Box::new(completion_menu)))
        .with_quick_completions(true)
        .with_edit_mode(Box::new(Emacs::new(key_bindings())))
        .with_ansi_colors(colors);

    let mut map = SourceMap::new();
    let mut entry = 1;
    loop {
        match editor.read_line(&EntryPrompt) {
            Ok(Signal::Success(text)) if text.trim().is_empty() => {}
            Ok(Signal::Success(text)) => {
                // Reedline adds the entry to history itself, but only keeps
                // the error; writing the file is up to us.
                let history_error = editor
                    .take_history_save_error()
                    .map(|err| err.to_string())
                    .or_else(|| editor.sync_history().err().map(|err| err.to_string()));
                if let Some(err) = history_error {
                    let message = format!("couldn't save the entry to history: {err}");
                    report(&emitter.render(&Diagnostic::warning(message), &map));
                }
                let name = format!("<repl:{entry}>");
                let id = map.add_file(name.as_str(), text.nfc().collect::<String>());
                build(&map, id, Some(&name), emitter);
                entry += 1;
            }
            Ok(Signal::CtrlD) => break,
            // Ctrl-C, and the signals this REPL never asks for.
            Ok(_) => {}
            Err(err) => {
                let message = format!("couldn't read a line: {err}");
                report(&emitter.render(&Diagnostic::error(message), &map));
                return ExitCode::FAILURE;
            }
        }
    }
    ExitCode::SUCCESS
}

/// Prints the explanation of `code`, or an error if there's no such code.
fn explain(code: &str, emitter: &Emitter) -> ExitCode {
    let explanation = code.parse::<Code>().ok().and_then(Code::explanation);
    if let Some(explanation) = explanation {
        anstream::print!("{explanation}");
        ExitCode::SUCCESS
    } else {
        let message = format!("`{code}` is not an error code");
        report(&emitter.render(&Diagnostic::error(message), &SourceMap::new()));
        ExitCode::FAILURE
    }
}

fn main() -> ExitCode {
    let cli = Cli::parse();
    anstream::ColorChoice::write_global(cli.color.into());
    let emitter = Emitter::new(cli.charset.resolve());

    if let Some(code) = &cli.explain {
        explain(code, &emitter)
    } else if let Some(path) = &cli.file {
        build_file(path, &emitter)
    } else {
        repl(&emitter)
    }
}
