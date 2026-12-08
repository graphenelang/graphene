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

use std::env;
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use clap::{Parser, ValueEnum};
use rustyline::DefaultEditor;
use rustyline::error::ReadlineError;
use unicode_normalization::UnicodeNormalization;

use graphene::diagnostic::Diagnostic;
use graphene::diagnostic::codes::Code;
use graphene::diagnostic::render::{Charset, Emitter};
use graphene::source::{FileId, SourceMap};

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
fn build(map: &SourceMap, id: FileId, emitter: &Emitter) -> usize {
    let file = &map[id];
    let mut lexer = graphene::lexer::Lexer::new(file);
    let errors = match lexer.tokenize() {
        Err(errors) => errors.clone(),
        Ok(tokens) => {
            println!("tokens: {tokens:?}");
            match graphene::parser::Parser::new(file, tokens).parse() {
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

    let errors = build(&map, id, emitter);
    match emitter.summary(errors) {
        Some(summary) => {
            report(&summary);
            ExitCode::FAILURE
        }
        None => ExitCode::SUCCESS,
    }
}

/// Reads lines and compiles each. Every entry becomes a file of its own in
/// one source map, named `<repl:N>`.
fn repl(emitter: &Emitter) -> ExitCode {
    let mut editor = match DefaultEditor::new() {
        Ok(editor) => editor,
        Err(err) => {
            let message = format!("couldn't start the line editor: {err}");
            report(&emitter.render(&Diagnostic::error(message), &SourceMap::new()));
            return ExitCode::FAILURE;
        }
    };

    let mut map = SourceMap::new();
    for entry in 1.. {
        match editor.readline(">> ") {
            Ok(line) => {
                if let Err(err) = editor.add_history_entry(line.as_str()) {
                    let message = format!("couldn't add the line to history: {err}");
                    report(&emitter.render(&Diagnostic::warning(message), &map));
                }
                let id = map.add_file(format!("<repl:{entry}>"), line.nfc().collect::<String>());
                build(&map, id, emitter);
            }
            Err(ReadlineError::Interrupted | ReadlineError::Eof) => break,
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
