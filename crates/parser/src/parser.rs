use ast::DataType;
//use ast::ast;
use config::{constants, stdlib};
use lexer::lexer::{Object, Token, TokenType};
use package_info::PackageInfo;
use std::collections::HashSet;

use std::fmt;
use std::path::PathBuf;
use utils::handle_reading_file;

#[derive(Debug, Clone)]
#[allow(unused)]
pub enum ParseError {
    ParseError(String, usize, usize, PathBuf),
    UnexpectedToken(String, usize, usize, PathBuf),
}
impl fmt::Display for ParseError {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            // TODO:
            // Add filename for better error messages
            ParseError::ParseError(error, line, col, file_name) => {
                write!(f, "SyntaxError: {}\nAt {}:{}:{}", error, file_name.to_str().unwrap(), line, col)
            }

            ParseError::UnexpectedToken(error, line, col, file_name) => {
                write!(f, "ParseError: {}\nAt {}:{}:{}", error, file_name.to_str().unwrap(), line, col, )
            }
        }
    }
}
impl std::error::Error for ParseError {}

macro_rules! matches_token {
    ($obj:expr, $($variant:expr),+ $(,)?) => {{
        // Calls check(...) for each variant; if any true -> advance() and true
        if $( $obj.check($variant) )||+ {
            $obj.advance();
            true
        } else {
            false
        }
    }};
}

pub struct Parser {
    compilation_unit: ast::CompilationUnit,
    tokens: Vec<Token>,
    errors: Vec<ParseError>,
    current: usize,
    contains_parse_error: bool,
    current_file: PathBuf,

    // file information
    project_dir: PathBuf,
    visited_files: HashSet<PathBuf>,
}

impl Parser {
    pub fn new(tokens: Vec<Token>, project_dir: PathBuf) -> Self {
        Self {
            compilation_unit: ast::CompilationUnit::new(),
            tokens,
            errors: Vec::new(),
            current: 0,
            contains_parse_error: false,
            current_file: PathBuf::new(),
            project_dir,
            visited_files: HashSet::new(),
        }
    }

    pub fn get_compilation_unit(&self) -> &ast::CompilationUnit {
        return &self.compilation_unit;
    }

    fn reset(&mut self, tokens: Vec<Token>) {
        self.tokens = tokens;
        self.errors = Vec::new();
        self.current = 0;
        self.contains_parse_error = false;
    }
}

impl Parser {
    pub fn parse(
        &mut self,
        module_name: &str,
        namespace: Vec<String>,
        is_main: bool,

        user_module: &mut PackageInfo,
    ) -> Result<(), ParseError> {
        let mut statements = Vec::new();
        while !self.is_end() {
            if let Some(statement) = self.statement() {
                statements.push(statement);
            }
        }
        
        // todo: return Vec<ParseError>
        if self.contains_parse_error {
            eprintln!("Error, Could not parse program due to: {:#?}", self.errors);
            panic!()
        }

        //add to compilation_unit
        let module = ast::Module::new(module_name.into(), statements.clone(), namespace.clone());
        if is_main {
            self.compilation_unit.add_global(module);
        } else {
            self.compilation_unit.add_module(namespace.clone(), module);
        }

        // Now also parse all source files present with the main source file as they land on the
        // same namespace

        if is_main {
            for file in user_module.get_source_namespace_files() {
                self.parse_file(file, namespace.clone(), user_module, true)?;
            }
        }

        //
        // parse all import dependencies
        //

        let imports: Vec<_> = statements
            .iter()
            .filter_map(|stmt| {
                if let ast::Statement::Import(i) = stmt {
                    Some(i)
                } else {
                    None
                }
            })
            .collect();

        for import in imports {
            let space = import.import_namespace.clone();
            // Get all the files in namespace
            let files = self.resolve_namespace(&space, user_module)?;
            for file in files {
                self.parse_file(file, space.clone(), user_module, false)?;
            }
        }


        Ok(())
    }

    pub fn dump_ast(&self, ast: Vec<ast::Statement>, out_file: PathBuf) {
        todo!();
        //let mut printer = ast::ast_printer::Printer::new(out_file);
        // TODO:
        // Handle Error handling
        //
        //    for statement in ast {
        //        match statement {
        //            ast::Statements::(stmt) => {
        //                    printer.generate_dump_dot(expr),
        //            },
        //            _ => unimplemented!(),
        //        }
        //    }
    }
}

// Production Rul
impl Parser {
    fn statement(&mut self) -> Option<ast::Statement> {
        if matches_token!(self, TokenType::Let) {
            match self.var_declaration() {
                Ok(vardecl) => return Some(ast::Statement::VariableDeclaration(vardecl)),
                Err(err) => {
                    self._report_error(err);
                    self.print_current_error();
                    self.synchronize();
                    return None;
                }
            }
        }

        if matches_token!(self, TokenType::Fn) {
            match self.function_definition() {
                Ok(func_def) => return Some(ast::Statement::FunctionDefinition(func_def)),
                Err(err) => {
                    self._report_error(err);
                    self.print_current_error();
                    self.synchronize();
                    return None;
                }
            }
        }

        if matches_token!(self, TokenType::Use) {
            match self.import_statement() {
                Ok(import_stmt) => return Some(ast::Statement::Import(import_stmt)),
                Err(err) => {
                    self._report_error(err);
                    self.print_current_error();
                    self.synchronize();
                    return None;
                }
            }
        }

        if matches_token!(self, TokenType::Return) {
            match self.return_statement() {
                Ok(ret_stmt) => return Some(ast::Statement::Return(ret_stmt)),
                Err(err) => {
                    self._report_error(err);
                    self.print_current_error();
                    self.synchronize();
                    return None;
                }
            }
        }

        if matches_token!(self, TokenType::Break) {
            match self.break_statement() {
                Ok(break_stmt) => return Some(ast::Statement::Break(break_stmt)),
                Err(err) => {
                    self._report_error(err);
                    self.print_current_error();
                    self.synchronize();
                    return None;
                }
            }
        }

        if matches_token!(self, TokenType::Continue) {
            match self.continue_stmt() {
                Ok(cont_stmt) => return Some(ast::Statement::Continue(cont_stmt)),
                Err(err) => {
                    self._report_error(err);
                    self.print_current_error();
                    self.synchronize();
                    return None;
                }
            }
        }

        if matches_token!(self, TokenType::Alien) {
            match self.alien_definition() {
                Ok(aliendef) => return Some(ast::Statement::AlienDefinition(aliendef)),
                Err(err) => {
                    self._report_error(err);
                    self.print_current_error();
                    self.synchronize();
                    return None;
                }
            }
        }

        if matches_token!(self, TokenType::Identifier) {
            // Check if equal is present so that we can confirm assignment statement
            if self.check(TokenType::Equal) {
                // Get both the identifier back
                self.backup();
                match self.assignment_statement() {
                    Ok(assign) => return Some(ast::Statement::Assignment(assign)),
                    Err(err) => {
                        self._report_error(err);
                        self.print_current_error();
                        self.synchronize();
                        return None;
                    }
                }
            } else {
                // Go to the identifier token
                self.backup();
            }
        }

        if let Ok(expr) = self.expression() {
            return Some(ast::Statement::Expr(expr));
        }

        self._report_error(ParseError::UnexpectedToken(
            self.peek().lexeme.clone(),
            self.peek().line,
            self.peek().column,
            self.current_file.clone(),
        ));
        self.print_current_error();
        self.synchronize();

        None
    }

    fn function_definition(&mut self) -> Result<ast::FunctionDefinition, ParseError> {
        let fn_name = self.consume(TokenType::Identifier, "Expected Function Name after `fn`")?;
        self.consume(TokenType::OpenPara, "Expected `(` after function name")?;

        let mut arguments = Vec::new();

        while !self.is_end() && !self.check(TokenType::ClosePara) {
            // Confirm if previous has a comma or open bracket
            if self.previous_check(TokenType::OpenPara) || self.check(TokenType::Comma) {
                if self.check(TokenType::Comma) {
                    self.advance();
                }
            } else {
                return Err(ParseError::UnexpectedToken(
                    format!(
                        "Unexpected Token Found: `{}`",
                        self.peek().lexeme.to_string()
                    ),
                    self.peek().line,
                    self.peek().column,
                    self.current_file.clone(),
                ));
            }

            let identifier = self.consume(
                TokenType::Identifier,
                format!(
                    "Parameter identifier expected, Found `{}`",
                    self.peek().lexeme
                )
                .as_str(),
            )?;
            let mut data_type = DataType::Unknown;
            if self.check(TokenType::Colon) {
                self.advance();
                let datatype_lexeme = self
                    .consume(
                        TokenType::Identifier,
                        format!("Expected Type, Found `{}`", self.peek().lexeme).as_str(),
                    )?
                    .lexeme;
                data_type = DataType::from(&datatype_lexeme);
            }
            arguments.push((identifier.lexeme.to_string(), data_type));
        }

        self.consume(
            TokenType::ClosePara,
            format!("Expected Closing para `)` found `{}`", self.peek().lexeme).as_str(),
        )?;

        // Now Check if Function return type is defined
        let mut return_type = DataType::Unit;

        if self.check(TokenType::RightArrow) {
            self.advance();
            let return_type_tok = self.consume(
                TokenType::Identifier,
                format!(
                    "Expected Function Return type after `->`, found: {}",
                    self.peek().lexeme
                )
                .as_str(),
            )?;
            return_type = DataType::from(&return_type_tok.lexeme);

            if fn_name.lexeme == "main" {
                if return_type != DataType::I32 {
                    return Err(ParseError::ParseError(
                        format!(
                            "main function should only return i32, found {}",
                            return_type.to_str()
                        ),
                        return_type_tok.line,
                        return_type_tok.column,
                        self.current_file.clone(),

                    ));
                }
            }
        }

        // Main function by default returns i32
        // Todo: move this to analyzer
        if fn_name.lexeme == "main" {
            return_type = DataType::I32;
        }

        let body = self.block_expression()?;

        return Ok(ast::FunctionDefinition {
            fn_name: fn_name,
            ret_type: return_type,
            fn_arguments: arguments,
            body,
        });
    }

    fn alien_definition(&mut self) -> Result<ast::AlienDefinition, ParseError> {
        let abi_name = self.consume(TokenType::String, "Expected ABI name after `alien`")?;
        self.consume(TokenType::Fn, "Expected `fn` keyword after ABI name")?;

        let fn_name = self.consume(TokenType::Identifier, "Expected Function Name after `fn`")?;
        self.consume(TokenType::OpenPara, "Expected `(` after function name")?;

        let mut arguments = Vec::new();

        while !self.is_end() && !self.check(TokenType::ClosePara) {
            // Confirm if previous has a comma or open bracket
            if self.previous_check(TokenType::OpenPara) || self.check(TokenType::Comma) {
                if self.check(TokenType::Comma) {
                    self.advance();
                }
            } else {
                return Err(ParseError::UnexpectedToken(
                    format!(
                        "Unexpected Token Found: `{}`",
                        self.peek().lexeme.to_string()
                    ),
                    self.peek().line,
                    self.peek().column,
                    self.current_file.clone(),
                ));
            }

            let identifier = self.consume(
                TokenType::Identifier,
                format!(
                    "Parameter identifier expected, Found `{}`",
                    self.peek().lexeme
                )
                .as_str(),
            )?;
            let mut data_type = DataType::Unknown;
            if self.check(TokenType::Colon) {
                self.advance();
                let datatype_lexeme = self
                    .consume(
                        TokenType::Identifier,
                        format!("Expected Type, Found `{}`", self.peek().lexeme).as_str(),
                    )?
                    .lexeme;
                data_type = DataType::from(&datatype_lexeme);
            }
            arguments.push((identifier.lexeme.to_string(), data_type));
        }

        self.consume(
            TokenType::ClosePara,
            format!("Expected Closing para `)` found `{}`", self.peek().lexeme).as_str(),
        )?;

        // Now Check if Function return type is defined
        // todo: revisit this. can abi function return unknown?
        let mut return_type = DataType::Unknown;

        if self.check(TokenType::RightArrow) {
            self.advance();
            let return_type_tok = self.consume(
                TokenType::Identifier,
                format!(
                    "Expected Function Return type after `->`, found: {}",
                    self.peek().lexeme
                )
                .as_str(),
            )?;
            return_type = DataType::from(&return_type_tok.lexeme);
        }

        // Consume semicolon if exists
        if self.check(TokenType::SemiColon) {
            self.advance();
        }

        return Ok(ast::AlienDefinition {
            abi_name: abi_name.lexeme,
            fn_name: fn_name.lexeme,
            ret_type: return_type,
            fn_arguments: arguments,
        });
    }

    fn import_statement(&mut self) -> Result<ast::ImportStmt, ParseError> {
        let mut import_namespace = Vec::new();
        loop {
            let import_name = self
                .consume(
                    TokenType::Identifier,
                    "import value expected after `use` statement",
                )?
                .lexeme;

            import_namespace.push(import_name);

            if !matches_token!(self, TokenType::Slash) {
                break;
            }
        }

        if self.check(TokenType::SemiColon) {
            self.advance();
        }

        return Ok(ast::ImportStmt { import_namespace });
    }

    fn return_statement(&mut self) -> Result<ast::ReturnStmt, ParseError> {
        let expr = self.expression().map(|x| Some(x)).unwrap_or_else(|_| None);

        if self.check(TokenType::SemiColon) {
            self.advance();
        }

        return Ok(ast::ReturnStmt { value: expr });
    }

    fn break_statement(&mut self) -> Result<ast::BreakStmt, ParseError> {
        if self.check(TokenType::SemiColon) {
            self.advance();
        }
        return Ok(ast::BreakStmt {});
    }

    fn continue_stmt(&mut self) -> Result<ast::ContinueStmt, ParseError> {
        if self.check(TokenType::SemiColon) {
            self.advance();
        }
        return Ok(ast::ContinueStmt {});
    }

    fn var_declaration(&mut self) -> Result<ast::VarDecl, ParseError> {
        let name = self.consume(TokenType::Identifier, "Expected Variable name")?;
        let mut data_type = None;

        if self.check(TokenType::Colon) {
            self.advance();
            let datatype_lexeme = self
                .consume(
                    TokenType::Identifier,
                    format!("Expected Type after `:`, found: `{}`", self.peek().lexeme).as_str(),
                )?
                .lexeme;
            data_type = Some(DataType::from(&datatype_lexeme));
        }

        self.consume(
            TokenType::Equal,
            "Expected `=`, and provide initializing value",
        )?;

        let initializer = self.expression()?;

        if self.check(TokenType::SemiColon) {
            self.advance();
        }

        Ok(ast::VarDecl {
            name: name.lexeme,
            // We need value
            value: initializer,
            data_type,
        })
    }

    fn assignment_statement(&mut self) -> Result<ast::Assign, ParseError> {
        let name = self.consume(TokenType::Identifier, "Expected Variable name")?;
        let _ = self.consume(
            TokenType::Equal,
            "Expected `=`, and provide initializing value",
        );

        let value = self.expression()?;

        if self.check(TokenType::SemiColon) {
            self.advance();
        }

        Ok(ast::Assign {
            name: name.lexeme,
            value,
        })
    }

    fn expression(&mut self) -> Result<ast::TypedExpr, ParseError> {
        return Ok(ast::TypedExpr::unknown(self.while_expression()?));
    }

    fn while_expression(&mut self) -> Result<ast::Expr, ParseError> {
        if matches_token!(self, TokenType::While) {
            let condition = self.expression()?;
            let body = self.block_expression()?;
            return Ok(ast::Expr::While {
                condition: Box::new(condition),
                body,
            });
        } else {
            return self.if_expression();
        }
    }

    fn if_expression(&mut self) -> Result<ast::Expr, ParseError> {
        if matches_token!(self, TokenType::If) {
            let condition = self.expression()?;
            let if_block = self.block_expression()?;
            let else_block = if matches_token!(self, TokenType::Else) {
                if self.check(TokenType::If) {
                    Some(vec![ast::Statement::Expr(ast::TypedExpr::unknown(
                        self.if_expression()?,
                    ))])
                } else {
                    Some(self.block_expression()?)
                }
            } else {
                None
            };

            return Ok(ast::Expr::If {
                condition: Box::new(condition),
                if_block,
                else_block,
            });
        } else {
            return self.logical();
        }
    }

    fn block_expression(&mut self) -> Result<Vec<ast::Statement>, ParseError> {
        self.consume(
            TokenType::OpenCurly,
            format!("Expected `{{`, Found: `{}`", self.peek().lexeme).as_str(),
        )?;
        let mut statements = Vec::new();

        while !self.is_end() && !self.check(TokenType::CloseCurly) {
            statements.push(match self.statement() {
                Some(st) => st,
                None => return Err(self.throw()),
            });
        }

        self.consume(
            TokenType::CloseCurly,
            "Expected }} after function definition",
        )?;

        return Ok(statements);
    }

    fn logical(&mut self) -> Result<ast::Expr, ParseError> {
        let mut expr = self.equality();

        if expr.is_err() {
            return expr;
        };

        while matches_token!(self, TokenType::And, TokenType::Or) {
            let operator = self.previous();
            let right = self.equality();

            if right.is_err() {
                return right;
            };

            expr = Ok(ast::Expr::Binary {
                left: Box::new(ast::TypedExpr::unknown(expr.unwrap())),
                op: ast::BinaryOp::from(operator.token_type),
                right: Box::new(ast::TypedExpr::unknown(right.unwrap())),
            })
        }

        return expr;
    }

    fn equality(&mut self) -> Result<ast::Expr, ParseError> {
        let mut expr = self.comparison();

        if expr.is_err() {
            return expr;
        };

        while matches_token!(self, TokenType::BangEqual, TokenType::EqualEqual) {
            let operator = self.previous();
            let right = self.comparison();

            if right.is_err() {
                return right;
            };

            expr = Ok(ast::Expr::Binary {
                left: Box::new(ast::TypedExpr::unknown(expr.unwrap())),
                op: ast::BinaryOp::from(operator.token_type),
                right: Box::new(ast::TypedExpr::unknown(right.unwrap())),
            })
        }

        return expr;
    }

    fn comparison(&mut self) -> Result<ast::Expr, ParseError> {
        let mut expr = self.term();

        if expr.is_err() {
            return expr;
        };

        while matches_token!(
            self,
            TokenType::Greater,
            TokenType::GreaterEqual,
            TokenType::Lesser,
            TokenType::LesserEqual
        ) {
            let operator = self.previous();
            let right = self.term();

            if right.is_err() {
                return right;
            };

            expr = Ok(ast::Expr::Binary {
                left: Box::new(ast::TypedExpr::unknown(expr.unwrap())),
                op: ast::BinaryOp::from(operator.token_type),
                right: Box::new(ast::TypedExpr::unknown(right.unwrap())),
            });
        }

        return expr;
    }

    fn term(&mut self) -> Result<ast::Expr, ParseError> {
        let mut expr = self.factor();

        if expr.is_err() {
            return expr;
        };

        while matches_token!(self, TokenType::Minus, TokenType::Plus) {
            let operator = self.previous();
            let right = self.factor();
            if right.is_err() {
                return right;
            };

            expr = Ok(ast::Expr::Binary {
                left: Box::new(ast::TypedExpr::unknown(expr.unwrap())),
                op: ast::BinaryOp::from(operator.token_type),
                right: Box::new(ast::TypedExpr::unknown(right.unwrap())),
            });
        }

        return expr;
    }

    fn factor(&mut self) -> Result<ast::Expr, ParseError> {
        let mut expr = self.unary();

        if expr.is_err() {
            return expr;
        };

        while matches_token!(self, TokenType::Slash, TokenType::Star, TokenType::Mod) {
            let operator = self.previous();
            let right = self.unary();

            if right.is_err() {
                return right;
            };

            expr = Ok(ast::Expr::Binary {
                left: Box::new(ast::TypedExpr::unknown(expr.unwrap())),
                op: ast::BinaryOp::from(operator.token_type),
                right: Box::new(ast::TypedExpr::unknown(right.unwrap())),
            });
        }

        return expr;
    }


    fn unary(&mut self) -> Result<ast::Expr, ParseError> {
        if matches_token!(self, TokenType::Bang, TokenType::Minus) {
            let operator = self.previous();
            let right = self.unary();

            if right.is_err() {
                return right;
            };

            return Ok(ast::Expr::Unary {
                op: ast::UnaryOp::from(operator.token_type),
                // This should be safe
                right: Box::new(ast::TypedExpr::unknown(right.unwrap())),
            });
        }

        return self.casting();
    }


    //
    // casting rule
    // E.g 10 as f32
    //

    fn casting(&mut self) -> Result<ast::Expr, ParseError> {
        let mut expr = self.call()?;
        
        while matches_token!(self, TokenType::As) {
            let target_type = self.consume(
                TokenType::Identifier,
                "Expected type after `as`"
            )?;

            expr = ast::Expr::Cast {
                expr: Box::new(ast::TypedExpr::unknown(expr)),
                target_type: DataType::from(&target_type.lexeme),
            };
        }

        Ok(expr)
    }

    fn call(&mut self) -> Result<ast::Expr, ParseError> {
        let mut expr = self.primary();

        if expr.is_err() {
            return expr;
        }

        let name = self.previous().lexeme;

        loop {
            if matches_token!(self, TokenType::OpenPara) {
                expr = self.finish_call(expr.unwrap(), name.clone());
            } else if matches_token!(self, TokenType::Dot) {
                expr = self.method_call(expr.unwrap(), name.clone());
            } else {
                break;
            }
        }

        return expr;
    }

    fn finish_call(&mut self, callee: ast::Expr, name: String) -> Result<ast::Expr, ParseError> {
        let mut arguments = Vec::new();

        if !self.check(TokenType::ClosePara) {
            loop {
                arguments.push(self.expression()?);

                if !self.check(TokenType::Comma) {
                    break;
                }
                self.advance(); // advance the comma
            }
        }

        self.consume(
            TokenType::ClosePara,
            "Expected closing bracket `)` after arguments",
        )?;

        if self.check(TokenType::SemiColon) {
            self.advance();
        }

        return Ok(ast::Expr::FunctionCall {
            name,
            callee: Box::new(ast::TypedExpr::unknown(callee)),
            args: arguments,
        });
    }

    // single level
    fn method_call(
        &mut self,
        callee: ast::Expr,
        module_name: String,
    ) -> Result<ast::Expr, ParseError> {
        let mut names = Vec::new();
        names.push(module_name.clone());
        names.push(
            self.consume(TokenType::Identifier, "expected function name after `.`")?
                .lexeme,
        );

        while self.check(TokenType::Dot) {
            self.advance();
            names.push(
                self.consume(TokenType::Identifier, "expected function name after `.`")?
                    .lexeme,
            );
        }

        let function_name: String = names.last().unwrap().into();

        self.consume(TokenType::OpenPara, "Expected `(` after method name")?;

        let call = self.finish_call(callee.clone(), function_name.clone())?;

        let args = match call {
            ast::Expr::FunctionCall { args, .. } => args,
            _ => unreachable!(),
        };

        return Ok(ast::Expr::MethodCall {
            call_namespace: names,
            callee: Box::new(ast::TypedExpr::unknown(callee)),
            args,
        });
    }

    fn primary(&mut self) -> Result<ast::Expr, ParseError> {
        if matches_token!(self, TokenType::True) {
            return Ok(ast::Expr::Literal(ast::Literal::Boolean(true)));
        }
        if matches_token!(self, TokenType::False) {
            return Ok(ast::Expr::Literal(ast::Literal::Boolean(false)));
        }
        if matches_token!(self, TokenType::None) {
            return Ok(ast::Expr::Literal(ast::Literal::None));
        }

        if matches_token!(self, TokenType::Number) {
            let number = self.previous();
            let obj = number.object.unwrap();
            if let Object::Integer(num) = obj {
                return Ok(ast::Expr::Literal(ast::Literal::Number(num as i64)));
            } else {
                panic!("Expected Integer in Token got: {:?}", obj)
            }
        }

        if matches_token!(self, TokenType::Float) {
            let number = self.previous();
            let obj = number.object.unwrap();
            if let Object::Float(num) = obj {
                return Ok(ast::Expr::Literal(ast::Literal::Float(num)));
            } else {
                panic!("Expected Integer in Token got: {:?}", obj)
            }
        }

        if matches_token!(self, TokenType::String) {
            let string = self.previous();
            let obj = string.object.unwrap();
            if let Object::String(str) = obj {
                return Ok(ast::Expr::Literal(ast::Literal::String(str)));
            } else {
                panic!("Expected Integer in Token got: {:?}", obj)
            }
        }

        if matches_token!(self, TokenType::OpenPara) {
            let expr = self.expression();
            if expr.is_err() {
                return Err(expr.err().unwrap());
            }

            if let Err(e) = self.consume(TokenType::ClosePara, "Expected ')' after expression") {
                return Err(e);
            }

            return Ok(ast::Expr::Grouping(Box::new(ast::TypedExpr::unknown(
                expr.unwrap().expr,
            ))));
        }

        if matches_token!(self, TokenType::Identifier) {
            let tok = self.previous();
            return Ok(ast::Expr::Variable {
                name: tok.lexeme.clone(),
                tok: tok,
            });
        }

        // Report unexpected token
        let token = self.peek();

        Err(ParseError::UnexpectedToken(
            format!("Unexpected Token: {}", token.lexeme),
            token.line,
            token.column,
            self.current_file.clone(),
        ))
    }
}

// Helper Functions
impl Parser {
    fn print_current_error(&self) {
        if self.errors.len() == 0 {
            return;
        }
        let error = self.errors.iter().nth(self.errors.len() - 1).unwrap();
        println!("{}", error);
    }

    fn throw(&self) -> ParseError {
        //if self.errors.len() == 0 {
        //    return;
        //}
        self.errors
            .iter()
            .nth(self.errors.len() - 1)
            .unwrap()
            .clone()
    }

    fn _report_error(&mut self, error: ParseError) {
        if !self.contains_parse_error {
            self.contains_parse_error = true;
        }
        self.errors.push(error);
    }

    fn consume(&mut self, t: TokenType, msg: &str) -> Result<Token, ParseError> {
        if self.check(t) {
            return Ok(self.advance());
        }
        let line = self.peek().line;
        let col = self.peek().column;
        return Err(ParseError::ParseError(msg.to_string(), line, col, self.current_file.clone()));
    }

    fn advance(&mut self) -> Token {
        if !self.is_end() {
            self.current += 1;
        }

        return self.previous();
    }

    fn previous(&self) -> Token {
        return self.tokens.get(self.current - 1).unwrap().clone();
    }

    fn backup(&mut self) {
        if self.current > 0 {
            self.current -= 1;
        }
    }

    fn previous_check(&self, t: TokenType) -> bool {
        if self.is_end() {
            false;
        }
        return self.previous().token_type == t;
    }

    fn check(&self, t: TokenType) -> bool {
        if self.is_end() {
            false;
        }
        return self.peek().token_type == t;
    }

    fn peek(&self) -> &Token {
        // TODO:
        // Handle this better
        return self.tokens.get(self.current).unwrap();
    }

    fn is_end(&self) -> bool {
        // TODO: Add EOF Type
        return self.peek().token_type == TokenType::EOF;
    }

    fn synchronize(&mut self) {
        self.advance();

        while !self.is_end() {
            if self.previous().token_type == TokenType::SemiColon {
                return;
            }

            if matches!(
                self.peek().token_type,
                TokenType::Use
                    | TokenType::Let
                    | TokenType::For
                    | TokenType::While
                    | TokenType::If
                    | TokenType::Return
            ) {
                return;
            }

            self.advance();
        }
    }
}

impl Parser {
    fn resolve_import_path(&self, name: String) -> Result<PathBuf, ParseError> {
        let file = name.clone() + constants::PINE_EXTENSION;

        // check current dir
        let project_file = self.project_dir.join(&file);
        if project_file.exists() {
            return Ok(project_file);
        }

        // check stdlib
        let stdlib_file = stdlib::stdlib_path().join(&file);
        if stdlib_file.exists() {
            return Ok(stdlib_file);
        }

        // error out

        Err(ParseError::ParseError(
            format!(
                "Could not find module: {}. Not part of standard library or present in current directory",
                name
            ),
            69,
            69,
            self.current_file.clone(),
        ))
    }

    fn resolve_namespace(&mut self, namespaces: &Vec<String>, user_package_info: &mut PackageInfo) -> Result<Vec<PathBuf>, ParseError> {
        // todo add current dir/user defined namespaces
        // check stdlib

        let mut namespace_root = stdlib::stdlib_path();
        for namespace in namespaces {
            namespace_root.push(namespace);
        }

        // Check if the import is a standard library module
        if namespace_root.exists() {
            Ok(utils::get_all_files_in_dir_as_path(
                namespace_root.as_os_str().to_str().unwrap(),
            ))
                // Check if the import is a user defined module import
        } else if namespaces.first().unwrap() == &user_package_info.package_name {
            // It must be a user defined module import

            let module_fetch = user_package_info.get_module(namespaces.clone());

            if module_fetch.is_none() {  
                return Err(ParseError::ParseError(
                    format!("Could not find module: {:?}", namespaces.join("/")),
                    69,
                    69,
                    self.current_file.clone(),
                ));
            }

            return Ok(module_fetch.unwrap().module_source_files);

        } else {

            Err(ParseError::ParseError(
                format!("Could not find module: {:?}", namespace_root),
                69,
                69,
                self.current_file.clone(),
            ))
        }
    }

    fn parse_file(&mut self, file: PathBuf, namespace: Vec<String>, user_module: &mut PackageInfo, is_main_namespace: bool) -> Result<(), ParseError> {
        if self.visited_files.contains(&file) {
            return Ok(());
        }
        self.visited_files.insert(file.clone());

        let source = handle_reading_file(&file);
        let tokens = lexer::lexer::lex(&source);
        self.reset(tokens);
        self.current_file = file.clone();
        self.parse(&file.to_str().unwrap(), namespace, is_main_namespace, user_module)?;
        self.current_file = "UNDEFINED".into();

        Ok(())
    }
}
