use std::path::PathBuf;

use crate::errors::{ParseError, AnalyzerError};
use crate::errors::{WarningMsg, ErrorMsg};

use utils::get_file_relative_path;

use colored::Colorize;

#[derive(Debug, Clone)]
pub enum DisplayError {
    Parser(ParseError),
    Analyzer(AnalyzerError),
    Compilation,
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

/// print the warning/error message
pub fn print_error(source: DisplayError) {
    let error_msg: String;
    match source {
        DisplayError::Parser(parse_error) => {
            match parse_error {
                ParseError::UnexpectedToken(msg, line, col, file) => {
                    let file = get_file_relative_path(file);
                    error_msg = format!(
                        "{}\n{} on {}:{}:{}",
                        "~ERROR~".red(),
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
                        "{}:\n{} on {}:{}:{}",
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
                        "{} {}:\n{} on {}:{}:{} in package: {}",
                        "~ERROR~: ".red(),
                        file_name.to_str().unwrap().green(),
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
                        "{} {}:\n{} on {}:{}:{} in package: {}",
                        "~WARNING~: ".yellow(),
                        file_name.to_str().unwrap().green(),
                        wmsg.message.yellow(),
                        file_name.to_str().unwrap().green(),
                        wmsg.line_no,
                        wmsg.column_no,
                        wmsg.package_name,
                    );
                }
            }
        }
        DisplayError::Compilation => unimplemented!(),
    }

    println!("{}\n", error_msg);
}
