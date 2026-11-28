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

use rustyline::error::ReadlineError;
use rustyline::DefaultEditor;
use unicode_normalization::UnicodeNormalization;

use clap::Parser;

#[derive(Parser)]
#[command(version, about, long_about = None)]
struct Cli {
    file: Option<String>,
}

fn build_source(source: &str) {
    let source = source.nfc().collect::<String>();
    let mut lexer = graphene::lexer::Lexer::new(&source);
    let result = lexer.tokenize();
    if let Err(err) = result {
        for err in err {
            println!("{err}");
        }
    } else if let Ok(tokens) = result {
        println!("tokens: {tokens:?}");
        let parser = graphene::parser::Parser::new(&source, tokens);
        let result = parser.parse();
        if let Err(err) = result {
            for err in err {
                println!("{err}");
            }
        } else if let Ok(program) = result {
            println!("program: {program:#?}");
        }
    }
}

fn build_file(file: String) {
    let source = std::fs::read_to_string(file);
    let source = match source {
        Ok(source) => source,
        Err(err) => {
            println!("Error reading file: {err}");
            return;
        }
    };

    build_source(&source);
}

fn repl() {
    let mut rl = DefaultEditor::new().expect("Failed to initialize readline");

    loop {
        let readline = rl.readline(">> ");
        match readline {
            Ok(line) => {
                rl.add_history_entry(line.as_str()).unwrap();
                build_source(&line);
            }
            Err(ReadlineError::Interrupted | ReadlineError::Eof) => break,
            Err(err) => {
                panic!("{err}");
            }
        }
    }
}

fn main() {
    let cli = Cli::parse();
    if let Some(file) = cli.file {
        build_file(file);
    } else {
        repl();
    }
}
