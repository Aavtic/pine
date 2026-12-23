use std::fmt;
use std::time::Duration;

use std::path::PathBuf;

//type ErrorMessage = String;
//type ErrorLine    = usize;
//type ErrorColumn  = usize;
//type ErrorFile = PathBuf;
//type ErrorInfo = (ErrorMessage, ErrorLine, ErrorColumn, ErrorFile);

#[derive(Debug, Clone)]
pub struct ErrorInfo {
    pub message: String,
    pub line: usize,
    pub column: usize,
    pub file: PathBuf,
}

#[derive(Clone, Debug)]
pub enum AnalyzerError {
    ErrorMessage(ErrorMsg),
    WarningMessage(WarningMsg),
}

impl From<ErrorMsg> for AnalyzerError {
    fn from(emsg: ErrorMsg) -> AnalyzerError {
        return AnalyzerError::ErrorMessage(emsg)
    }
}

impl From<WarningMsg> for AnalyzerError {
    fn from(wmsg: WarningMsg) -> AnalyzerError {
        return AnalyzerError::WarningMessage(wmsg);
    }
}

#[derive(Debug, Clone)]
pub enum CompilationMessage {
    Error(CompilationError),
    Message(CompilationMsg)
}

type ModuleName = String;

#[derive(Debug, Clone)]
pub enum CompilationMsg {
    CompilationStage(ModuleName), // track Compiling module...
    BuildingStage(ModuleName),     // Building module...
    Done(Duration),                     // How much time the compilation process took Done in 12ms
}

#[derive(Debug, Clone)]
pub struct CompilationError {
    pub error: ErrorMsg,
}

#[derive(Debug, Clone)]
pub struct ErrorMsg {
    pub file_name: String,
    pub package_name: String,

    pub message: String,
    pub line_no: usize,
    pub column_no: usize,
}

impl fmt::Display for ErrorMsg {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, r#"Error {}
at {}:{}:{} in package: {}"#, self.message, self.file_name, self.line_no, self.column_no, self.package_name)
    }
}


pub trait IntoError {
    fn create_error(self) -> ErrorMsg;
}

pub trait ErrorCreation {
    fn add_line(&mut self, line_no: usize) -> &mut ErrorMsg;
    fn add_column(&mut self, column_no: usize) -> &mut ErrorMsg;
    fn add_file_name(&mut self, file_name: &str) -> &mut ErrorMsg;
    fn add_package_name(&mut self, package_name: &str) -> &mut ErrorMsg;
}

impl ErrorMsg {
    pub fn new() -> Self {
        return Self {
            file_name: String::new(),
            package_name: String::new(),

            message: String::new(),
            line_no: 0,
            column_no: 0,
        }
    }

    pub fn from(message: String) -> Self {
        return Self {
            file_name: String::new(),
            package_name: String::new(),

            message,
            line_no: 0,
            column_no: 0,
        }

    }

    pub fn message(error_message: String, line_no: usize, column_no: usize, file_name: String, package_name: String) -> String {
        format!(r#"Error {error_message}
at {file_name}:{line_no}:{column_no} in package: {package_name}"#)
    }
}

//impl DescError for ErrorMsg {}

impl IntoError for String {
    fn create_error(self) -> ErrorMsg {
        return ErrorMsg::from(self)
    }

}


impl ErrorCreation for ErrorMsg {
    fn add_line(&mut self, line: usize) -> &mut ErrorMsg {
        self.line_no = line;
        return self;
    }

    fn add_column(&mut self, column_no: usize) -> &mut ErrorMsg {
        self.column_no = column_no;
        return self;
    }

    fn add_file_name(&mut self, file_name: &str) -> &mut ErrorMsg {
        self.file_name = file_name.to_string();
        return self;
    }

    fn add_package_name(&mut self, package_name: &str) -> &mut ErrorMsg {
        self.package_name= package_name.to_string();
        return self;
    }
}


#[derive(Debug, Clone)]
pub struct WarningMsg {
    pub file_name: String,
    pub package_name: String,

    pub message: String,
    pub line_no: usize,
    pub column_no: usize,
}

impl fmt::Display for WarningMsg {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, r#"Warning {}
at {}:{}:{} in package: {}"#, self.message, self.file_name, self.line_no, self.column_no, self.package_name)
    }
}


#[derive(Debug, Clone)]
#[allow(unused)]
pub enum ParseError {
    ParseError(ErrorInfo),
    UnexpectedToken(String, usize, usize, PathBuf),
    ContainsParseErrors // cannot continue parsing
}

impl fmt::Display for ParseError {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            // TODO:
            // Add filename for better error messages
            ParseError::ParseError(error_info) => {
                let error = error_info.message.clone();
                let line = error_info.line;
                let col = error_info.column;
                let file_name = error_info.file.clone();
                write!(f, "SyntaxError: {}\nAt {}:{}:{}", error, file_name.to_str().unwrap(), line, col)
            }

            ParseError::UnexpectedToken(error, line, col, file_name) => {
                write!(f, "ParseError: {}\nAt {}:{}:{}", error, file_name.to_str().unwrap(), line, col, )
            }

            ParseError::ContainsParseErrors => {
                write!(f, "ParseError: cannot parse further files due to the errors")
            }
        }
    }
}


    //ParseError(String, usize, usize, PathBuf),
    //UnexpectedToken(String, usize, usize, PathBuf),
    //ContainsParseErrors // cannot continue parsing
impl From<ErrorInfo> for ParseError {
    fn from(parse_error: ErrorInfo) -> ParseError {
        return ParseError::ParseError(parse_error);
    }
}

impl std::error::Error for ParseError {}
