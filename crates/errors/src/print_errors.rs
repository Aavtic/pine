use std::path::PathBuf;

use crate::errors::{ParseError, AnalyzerError, CompilationError};
use crate::errors::{WarningMsg, ErrorMsg, CompilationMsg, CompilationMessage};

use utils::get_file_relative_path;

use colored::Colorize;

#[derive(Debug, Clone)]
pub enum DisplayError {
    Parser(ParseError),
    Analyzer(AnalyzerError),
    Compilation(CompilationMessage),
}

impl From<ParseError> for DisplayError {
    fn from(pe: ParseError) -> DisplayError {
        DisplayError::Parser(pe)
    }
}

impl From<ErrorMsg> for DisplayError {
    fn from(emsg: ErrorMsg) -> DisplayError {
        DisplayError::Analyzer(AnalyzerError::from(emsg))
    }
}

impl From<WarningMsg> for DisplayError {
    fn from(wmsg: WarningMsg) -> DisplayError {
        DisplayError::Analyzer(AnalyzerError::from(wmsg))
    }
}

impl From<CompilationError> for DisplayError {
    fn from(ce: CompilationError) -> DisplayError {
        DisplayError::Compilation(CompilationMessage::Error(ce))
    }
}

impl From<CompilationMsg> for DisplayError {
    fn from(cmg: CompilationMsg) -> DisplayError {
        DisplayError::Compilation(CompilationMessage::Message(cmg))
    }
}

pub trait ErrorDisplayable: Into<DisplayError> {}

impl <T: Into<DisplayError>> ErrorDisplayable for T {}

/// print the warning/error message
pub fn print_error<T: ErrorDisplayable>(source: T) {
    let source: DisplayError = source.into();
    let mut newline = true;

    let error_msg: String;
    match source {
        DisplayError::Parser(parse_error) => {
            match parse_error {
                ParseError::UnexpectedToken(msg, line, col, file) => {
                    let file = get_file_relative_path(file);
                    error_msg = format!(
                        "{}: {}\n\t --> on {}:{}:{}",
                        "~ERROR~".bright_red(),
                        msg.red(),
                        file.to_str().unwrap().yellow(),
                        line,
                        col
                    );
                }

                ParseError::ParseError(einfo) => {
                    let file = get_file_relative_path(einfo.file);
                    let (msg, file, line, col) = (
                        einfo.message,
                        file,
                        einfo.line,
                        einfo.column
                    );
                    error_msg = format!(
                        "{}: {}\n\t --> on {}:{}:{}",
                        "~ERROR~".red(),
                        msg.yellow(),
                        file.to_str().unwrap().bright_green(),
                        line,
                        col
                    );
                },
                ParseError::ContainsParseErrors => { return }
            }
        },
        DisplayError::Analyzer(analysys_error) => {
            match analysys_error {
                AnalyzerError::ErrorMessage(emsg) => {
                    let file_name = get_file_relative_path(PathBuf::from(emsg.file_name.clone()));
                    error_msg = format!(
                        "{}: {}\n\t --> on {}:{}:{} in package: {}",
                        "~ERROR~: ".bright_red().blink(),
                        emsg.message.red(),
                        file_name.to_str().unwrap().green(),
                        emsg.line_no,
                        emsg.column_no,
                        emsg.package_name,
                    );
                }

                AnalyzerError::WarningMessage(wmsg) => {
                    let file_name = get_file_relative_path(PathBuf::from(wmsg.file_name.clone()));
                    error_msg = format!(
                        "{} {}:\n\t --> on {}:{}:{} in package: {}",
                        "~WARNING~: ".yellow(),
                        wmsg.message.yellow(),
                        file_name.to_str().unwrap().green(),
                        wmsg.line_no,
                        wmsg.column_no,
                        wmsg.package_name,
                    );
                }
            }
        }
        DisplayError::Compilation(cm) => {
            match cm {
                CompilationMessage::Error(ce) => {
                    let file_name = get_file_relative_path(PathBuf::from(ce.error.file_name));
                    error_msg = format!(
                        "{}: {}:\n\t --> on {}:{}:{} in package: {}",
                        "~ERROR~: ".bright_red().blink(),
                        ce.error.message.red(),
                        file_name.to_str().unwrap().green(),
                        ce.error.line_no,
                        ce.error.column_no,
                        ce.error.package_name,
                    );
                },
                CompilationMessage::Message(cm) => {
                    newline = false;
                    match cm {
                        CompilationMsg::CompilationStage(module_name) => {
                            error_msg = format!(
                                "{} {}",
                                "Compiling".bright_green(),
                                module_name.bright_cyan(),
                            );
                        },
                        CompilationMsg::BuildingStage(module_name) => {
                            error_msg = format!(
                                "{} {}",
                                "Building".bright_green(),
                                module_name.bright_yellow(),
                            );
                        }

                        CompilationMsg::Done(dur) => {
                            error_msg = format!(
                                "{} {} {:.5}{}",
                                "Done".bright_green(),
                                "in",
                                dur.as_secs_f32().to_string().bright_green(),
                                "s".yellow(),
                            );
                        }
                    }
                }
            }
        },
    }

    println!("{}{}", error_msg, if newline { "\n" } else { "" });
}
