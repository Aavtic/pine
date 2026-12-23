use std::collections::HashMap;
use std::path::PathBuf;

use crate::{function::Function, variable::Variable};

use analyzer::analyzer::INBUILT_FUNCTIONS;
use errors::errors::{CompilationError, ErrorMsg};

pub const INBUILT_FUNCTIONS_TO_ABI: [&str; 2] = ["pine_print", "pine_println"];

// compile time assert
macro_rules! const_assert {
    ($x:expr) => {
        const _: () = ::core::assert!($x);
    };
}
const_assert!(INBUILT_FUNCTIONS.len() == INBUILT_FUNCTIONS_TO_ABI.len());

use ast::{DataType, Expr, Imports, NamespaceType, Literal, Statement};

use inkwell::{
    AddressSpace, FloatPredicate, IntPredicate,
    basic_block::BasicBlock,
    builder::Builder,
    context::Context,
    module::Module,
    types::{BasicMetadataTypeEnum, BasicType, BasicTypeEnum, FunctionType},
    values::{
        BasicMetadataValueEnum, BasicValue, BasicValueEnum, FunctionValue, IntValue, PointerValue,
    },
};

pub struct CodeGenModules<'ctx> {
    pub modules: HashMap<String, CodeGen<'ctx>>,
}

impl<'ctx> CodeGenModules<'ctx> {
    pub fn new() -> Self {
        return Self {
            modules: HashMap::new(),
        };
    }

    fn insert_module(&mut self, name: &str, codegen: CodeGen<'ctx>) {
        self.modules.insert(name.to_string(), codegen);
    }

    //fn get_module(&self, name: &str) -> Option<&CodeGen<'ctx>> {
    //    return self.modules.get(name.into());
    //}
}

impl<'ctx> CodeGenModules<'ctx> {
    pub fn compile(
        &mut self,
        ctx: &'ctx Context,
        compilation_unit: ast::CompilationUnit,
        _parallel_compilation: bool,
    ) -> Result<Vec<(String, Module<'ctx>, NamespaceType)>, CompilationError> {
        let mut modules = Vec::new();
        let mut root_path = Vec::new();

        // compile all modules
        // in all namespaces
        let root = compilation_unit.get_root_namespace();
        self.compile_namespace(ctx, root, &mut root_path, &mut modules)?;

        return Ok(modules);
    }

    pub fn compile_namespace(
        &mut self,
        ctx: &'ctx Context,
        namespace: ast::Namespace,
        namespace_path: &mut NamespaceType,
        modules: &mut Vec<(String, Module<'ctx>, NamespaceType)>,
    ) -> Result<(), CompilationError> {
        // collect all exports of each module in the namespace

        let namespace_modules_export = namespace.get_all_modules().into_iter()
            .map(|module| (module.name, module.ast)).collect::<Vec<_>>();

        // compile the root modules
        for module in namespace.get_all_modules() {
            let mut codegen = CodeGen::new(&ctx, &module.name, &get_module_name_from_file(&module.name), namespace_path);
            let ast = module.ast;
            let imports = module.imports;
            // Inject the exports of all modules other than current
            // module in this namespace to this module

            let exports_to_inject = namespace_modules_export.clone()
                .into_iter()
                .filter(|module_export| module_export.0 != module.name)
                .map(|module_export| module_export.1).collect::<Vec<_>>();

            let module_ref = codegen.compile(&ast, imports, exports_to_inject)?;
            if module_ref.verify().is_err() {
                module_ref.print_to_stderr();
                panic!("Invalid LLVM IR");
            }

            modules.push((module.name, module_ref.clone(), namespace_path.clone()));
        }

        // recursively compile all the modules in every namespace
        // TODO: Only compile the modules which are used
        for (name, space) in namespace.get_all_namespaces() {
            namespace_path.push(name);
            self.compile_namespace(ctx, space, namespace_path, modules, )?;
            namespace_path.pop().unwrap();
        }

        Ok(())

    }
}

pub struct CodeGen<'ctx> {
    context: &'ctx Context,
    builder: Builder<'ctx>,
    file_path: PathBuf, // for reference to find what happened in which file
    module: Module<'ctx>,

    variables: HashMap<String, Variable<'ctx>>,
    functions: HashMap<String, Function<'ctx>>,
    imports: Imports,
    //variables: HashMap<String, >
    current_fn: Option<Function<'ctx>>,

    // maintain the loop stack (for use by continue and break)
    loop_stack: Vec<(BasicBlock<'ctx>, BasicBlock<'ctx>)>,

    // namespace of the this module: for unique symbol creation
    namespace: NamespaceType
}

impl<'ctx> CodeGen<'ctx> {
    pub fn create_context() -> Context {
        inkwell::targets::Target::initialize_all(&inkwell::targets::InitializationConfig::default());
        inkwell::context::Context::create()
    }

    pub fn new(context: &'ctx Context, file_path: &str, module_name: &str, namespace: &NamespaceType) -> Self {
        let module = context.create_module(module_name);
        let file_path = PathBuf::from(file_path);
        let builder = context.create_builder();

        module.set_source_file_name(&format!("{}.alp", module_name));
        module.set_triple(&inkwell::targets::TargetMachine::get_default_triple());

        module
            .add_global_metadata(
                "ident",
                &context.metadata_node(&[context
                    .metadata_string(&format!(
                        "pine compiler version {}",
                        env!("CARGO_PKG_VERSION")
                    ))
                    .into()]),
            )
            .unwrap();

        let variables = HashMap::new();
        let functions = HashMap::new();
        let imports = Imports::new();
        let loop_stack = Vec::new();
        let current_fn = None;

        Self {
            context,
            builder,
            file_path,
            module,
            variables,
            functions,
            imports,
            current_fn,
            loop_stack,
            // TODO: try to make it a reference
            namespace: namespace.clone(),
        }
    }

    pub fn compile(
        &mut self,
        statements: &Vec<Statement>,
        imports: Imports,

        namespace_ast: Vec<Vec<Statement>>
    ) -> Result<&Module<'ctx>, CompilationError> {
        // Populate all the imports
        // To Only declare them, on demand
        self.imports = imports;

        // Phase 1 delcare all functions
        for statement in statements {
            if let Statement::FunctionDefinition(fndef) = statement {
                self.declare_function(fndef.clone());
            }
        }

        // Phase 2 declare all alien functions
        for statement in statements {
            if let Statement::AlienDefinition(aliendef) = statement {
                self.declare_alien_function(aliendef.clone());
            }
        }

        // Phase 3 Inject all the functions / variables from the neighbouring modules

        for ast in namespace_ast {
            for statement in ast {
                if let Statement::FunctionDefinition(fndef) = statement {
                    self.declare_function(fndef);
                }
            }
        }

        // Phase 4 Compile all statements
        for statement in statements {
            if let Statement::FunctionDefinition(_) = statement {
                self.compile_statement(statement, None)?;

                let function = self.current_fn.as_ref().unwrap().value;
                let last_block = function.get_last_basic_block().unwrap();

                if last_block.get_terminator().is_none() {
                    self.builder.position_at_end(last_block);

                    match function.get_type().get_return_type() {
                        Some(ret_ty) => {
                            // Non-void function -> implicit return value
                            let zero = ret_ty.const_zero();
                            self.builder.build_return(Some(&zero)).unwrap();
                        }
                        None => {
                            // Void function
                            self.builder.build_return(None).unwrap();
                        }
                    }
                }
            }
        }

        //println!("functions: {:#?}", self.functions);
        //
        //let main_fn = self.functions.get("main").unwrap();
        //let verified = main_fn.value.verify(false);
        //println!("main function datatype: {:?} is_verified: {}", main_fn.datatype, verified);
        //if main_fn.datatype == DataType::I32 && verified {
        //    self.builder
        //        .position_at_end(main_fn.value.get_last_basic_block().unwrap());
        //
        //    if main_fn.value.get_last_basic_block().unwrap().get_terminator().is_none() {
        //        self.builder
        //            .build_return(Some(&self.context.i32_type().const_int(0, false)))
        //            .unwrap();
        //    }
        //}

        return Ok(&self.module);
    }
}

impl<'ctx> CodeGen<'ctx> {
    fn compile_statement(
        &mut self,
        statement: &Statement,
        prefix: Option<String>,
    ) -> Result<Option<BasicValueEnum<'ctx>>, CompilationError> {
        match statement {
            Statement::FunctionDefinition(fndef) => {
                let fn_name = fndef.fn_name.clone();

                // Check if function is declared before
                //let function = self
                //    .functions
                //    .get(&fn_name.lexeme)
                let is_main_function = self.heirarchial_fn_name(
                            &self.namespace,
                            &fn_name.lexeme,
                    ).eq("main");
                // todo: 
                // to support for functions inside a function
                // when the following statement errors out, check if this 
                // definition is inside a funciton so it can be defined on demand
                let function = self
                    .get_function(&self.heirarchial_fn_name(
                            &self.namespace,
                            &fn_name.lexeme,
                    ))
                    .cloned()
                    .ok_or_else(||  self.compilation_error(format!("Function {} is not declared", fn_name.lexeme)))?;

                // Create entry block
                let entry = self.context.append_basic_block(function.value, "entry");
                self.builder.position_at_end(entry);

                // save current function - to dynamically allocate variables to current function
                // scope

                self.current_fn = Some(function.clone());
                self.variables.clear();

                // Allocate parameters
                for (i, (name, datatype)) in fndef.fn_arguments.iter().enumerate() {
                    let param_value = function.value.get_nth_param(i as u32).unwrap();
                    let datatype = datatype.clone();
                    let alloca = self
                        .create_entry_block_alloca(&function.value, name, &datatype)
                        .unwrap();

                    self.builder.build_store(alloca.0, param_value).unwrap();
                    self.variables.insert(
                        name.clone(),
                        Variable {
                            datatype: datatype,
                            ptr: alloca.0,
                            llvm_type: alloca.1,
                        },
                    );
                }

                // compile function body
                let mut last_value = None;
                for body_stmt in fndef.body.iter() {
                    last_value = self.compile_statement(body_stmt, None)?;
                }

                if self
                    .builder
                    .get_insert_block()
                    .unwrap()
                    .get_terminator()
                    .is_none()
                {
                    match (fndef.ret_type.clone(), last_value) {
                        (DataType::Unit, _) => {
                            self.builder.build_return(None).unwrap();
                        },
                        (expected, Some(last_value_type)) => {
                            let actual = self.get_basic_type(expected.clone());

                            if last_value_type.get_type() != actual {
                                return Err(self.compilation_error(format!(
                                    "Return type mismatch: expected {:?}, found {:?} in funciton: {}",
                                    expected,
                                    last_value_type.get_type(),
                                    fndef.fn_name.lexeme
                                )));
                            }
                            self.builder.build_return(Some(&last_value_type)).unwrap();
                        },
                        (expected, None) => {
                            // Main function is handled separately by automatically
                            // returning 0 if nothing is specified
                            if !is_main_function {
                                return Err(self.compilation_error(format!(
                                        "{} Function must return a value of type {:?}",
                                        fndef.fn_name.lexeme,
                                        expected
                                )));
                            }
                        }
                    }
                }
                return Ok(None);
            }

            Statement::VariableDeclaration(vardecl) => {
                let expr = vardecl.clone().value;
                let val = self.compile_expression(expr.expr, vardecl.data_type.clone())?
                    .ok_or_else(|| self.compilation_error(format!("Expected value found Unit in variable: {}", vardecl.name)))?;

                if let Some(variable) = self.variables.get(&vardecl.name) {
                    self.builder.build_store(variable.ptr, val).unwrap();
                } else {
                    let current_fn = self.current_fn.clone().unwrap();
                    let datatype = vardecl.data_type.clone().unwrap();
                    let alloca = self.create_entry_block_alloca(
                        &current_fn.value,
                        &vardecl.name,
                        &datatype,
                    ).map_err(|err| self.compilation_error(err))?;
                    self.builder.build_store(alloca.0, val).unwrap();
                    self.variables.insert(
                        vardecl.name.clone(),
                        Variable {
                            datatype: datatype,
                            llvm_type: alloca.1,
                            ptr: alloca.0,
                        },
                    );
                }

                // statements don't need to return except for return
                return Ok(None);

                //return Ok(Some(
                //        match expr.ty {
                //            DataType::I32 => val.into_int_value(),
                //            DataType::I64 => val.into_int_value(),
                //            DataType::U32 => val.into_int_value(),
                //            DataType::U64 => val.into_int_value(),
                //            DataType::F32 => val.into_float_value(),
                //            DataType::F64 => val.into_float_value(),
                //
                //            _ => unimplemented!(),
                //        }
                //));
            }

            Statement::AlienDefinition(_) => Ok(None),

            Statement::Assignment(assign) => {
                if let Some(variable) = self.variables.clone().get(&assign.name) {
                    let compiled_value = self
                        .compile_expression(
                            assign.value.expr.clone(),
                            Some(variable.datatype.clone()),
                        )?.ok_or_else(|| self.compilation_error("Expected value, found Unit".into()))?;

                    self.builder
                        .build_store(variable.ptr, compiled_value)
                        .unwrap();
                } else {
                    panic!(
                        "{}",
                        format!("assignment to undefined variable: {}", assign.name.clone())
                    );
                }
                //Ok(Some(compiled_value.into_int_value()))
                return Ok(None);
            }

            Statement::Return(ret_stmt) => {
                let ret_ty = self.current_fn.as_ref().unwrap().datatype.clone();
                if let Some(expr) = &ret_stmt.value {
                    let value = self.compile_expression(expr.expr.clone(), Some(ret_ty))?
                        .ok_or_else(|| self.compilation_error("Expected value found Unit".into()))?;
                    self.builder.build_return(Some(&value)).unwrap();
                    return Ok(None);
                } else {
                    let function = self.current_fn.clone().unwrap();
                    if function.datatype != DataType::Void {
                        return Err(self.compilation_error(format!(
                            "Return value expected. Expected: {}",
                            function.datatype.to_str()
                        )));
                    }
                    self.builder.build_return(None).unwrap();

                    return Ok(None);
                }
            }

            Statement::Break(_) => {
                let (_, end_bb) = self.loop_stack.last().unwrap().clone();
                self.builder.build_unconditional_branch(end_bb).unwrap();
                Ok(None)
            }

            Statement::Continue(_) => {
                let (cond_bb, _) = self.loop_stack.last().unwrap().clone();
                self.builder.build_unconditional_branch(cond_bb).unwrap();
                Ok(None)
            }

            Statement::Expr(expr) => {
                let value = self.compile_expression(expr.expr.clone(), Some(expr.ty.clone()))?;
                return Ok(value);
            }

            Statement::Import(importStmt) => {
                todo!();
            }
        }
    }

    fn compile_expression(
        &mut self,
        expression: Expr,
        expected: Option<DataType>,
    ) -> Result<Option<BasicValueEnum<'ctx>>, CompilationError> { // It is Option<BasicValueEnum because None
                                                        // represents Unit type which can't be
                                                        // represented in llvm>
        // Todo : Check expected
        match expression {
            Expr::Literal(lit) => self.compile_value(lit, expected).map(Some),

            Expr::Variable { name, .. } => {
                let variable = self
                    .variables
                    .get(&name)
                    .ok_or_else(|| self.compilation_error(format!("Undefined variable {}", name)))?;
                let val = self
                    .builder
                    .build_load(variable.llvm_type, variable.ptr, &name)
                    .unwrap();

                // TODO:
                // Return the corresponding type
                Ok(Some(val.as_basic_value_enum()))
            }

            Expr::Unary { op, right } => {
                let expr_ty = right.ty.clone();
                let val = self.compile_expression(right.expr, Some(right.ty))?
                    .ok_or_else(|| self.compilation_error("Expected value found Unit".into()))?;

                match op {
                    ast::UnaryOp::Bang => {
                        return Ok(Some(self
                            .builder
                            .build_not(val.into_int_value(), "not")
                            .unwrap()
                            .as_basic_value_enum()));
                    }
                    ast::UnaryOp::Minus => {
                        match expr_ty {
                            DataType::I32 | DataType::I64 | DataType::U32 | DataType::U64 => {
                                return Ok(Some(self
                                        .builder
                                        .build_int_neg(val.into_int_value(), "neg")
                                        .unwrap()
                                        .as_basic_value_enum()));
                            },
                            DataType::F32 | DataType::F64 => {
                                return Ok(Some(self
                                        .builder
                                        .build_float_neg(val.into_float_value(), "neg")
                                        .unwrap()
                                        .as_basic_value_enum()));
                            },
                            _ => Err(self.compilation_error(format!("Invalid datatype to negate {}", expr_ty.to_str())))
                        }
                    }
                }
            }

            Expr::Binary { left, op, right } => {
                let ty = left.ty.clone();

                let l = self.compile_expression(left.expr, Some(left.ty.clone()))?;
                let r = self.compile_expression(right.expr, Some(left.ty))?;

                use ast::BinaryOp;

                match op {
                    // Sweet killer!
                    // Sweet!
                    // TODO: This depends on type. check if it is float then act accordingly
                    BinaryOp::Plus => {
                        return Ok(match ty {
                            DataType::I32 => Some(self
                                // implement this for all the following expects
                                .builder
                                .build_int_add(l.ok_or_else(|| self.compilation_error("Expected value, found Unit".into()))?.into_int_value(), r.ok_or_else(|| self.compilation_error("Expected value, found Unit".into()))?.into_int_value(), "add")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::I64 => Some(self
                                .builder
                                .build_int_add(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "add")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::U32 => Some(self
                                .builder
                                .build_int_add(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "add")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::U64 => Some(self
                                .builder
                                .build_int_add(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "add")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::F32 => Some(self
                                .builder
                                .build_float_add(l.expect("Expected value, found Unit").into_float_value(), r.expect("Expected value, found Unit").into_float_value(), "add")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::F64 => Some(self
                                .builder
                                .build_float_add(l.expect("Expected value, found Unit").into_float_value(), r.expect("Expected value, found Unit").into_float_value(), "add")
                                .unwrap()
                                .as_basic_value_enum()),

                            _ => unimplemented!(),
                        });
                    }
                    BinaryOp::Minus => {
                        return Ok(match ty {
                            DataType::I32 => Some(self
                                .builder
                                .build_int_sub(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "sub")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::I64 => Some(self
                                .builder
                                .build_int_sub(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "sub")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::U32 => Some(self
                                .builder
                                .build_int_sub(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "sub")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::U64 => Some(self
                                .builder
                                .build_int_sub(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "sub")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::F32 => Some(self
                                .builder
                                .build_float_sub(l.expect("Expected value, found Unit").into_float_value(), r.expect("Expected value, found Unit").into_float_value(), "sub")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::F64 => Some(self
                                .builder
                                .build_float_sub(l.expect("Expected value, found Unit").into_float_value(), r.expect("Expected value, found Unit").into_float_value(), "sub")
                                .unwrap()
                                .as_basic_value_enum()),

                            _ => unimplemented!(),
                        });
                    }
                    BinaryOp::Star => {
                        return Ok(match ty {
                            DataType::I32 => Some(self
                                .builder
                                .build_int_mul(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "mul")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::I64 => Some(self
                                .builder
                                .build_int_mul(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "mul")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::U32 => Some(self
                                .builder
                                .build_int_mul(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "mul")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::U64 => Some(self
                                .builder
                                .build_int_mul(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "mul")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::F32 => Some(self
                                .builder
                                .build_float_mul(l.expect("Expected value, found Unit").into_float_value(), r.expect("Expected value, found Unit").into_float_value(), "mul")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::F64 => Some(self
                                .builder
                                .build_float_mul(l.expect("Expected value, found Unit").into_float_value(), r.expect("Expected value, found Unit").into_float_value(), "mul")
                                .unwrap()
                                .as_basic_value_enum()),

                            _ => unimplemented!(),
                        });
                    }
                    BinaryOp::Slash => {
                        return Ok(match ty {
                            DataType::I32 => Some(self
                                .builder
                                .build_int_signed_div(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "div")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::I64 => Some(self
                                .builder
                                .build_int_signed_div(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "div")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::U32 => Some(self
                                .builder
                                .build_int_signed_div(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "div")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::U64 => Some(self
                                .builder
                                .build_int_signed_div(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "div")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::F32 => Some(self
                                .builder
                                .build_float_div(l.expect("Expected value, found Unit").into_float_value(), r.expect("Expected value, found Unit").into_float_value(), "div")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::F64 => Some(self
                                .builder
                                .build_float_div(l.expect("Expected value, found Unit").into_float_value(), r.expect("Expected value, found Unit").into_float_value(), "div")
                                .unwrap()
                                .as_basic_value_enum()),

                            _ => unimplemented!(),
                        });
                    }
                    BinaryOp::Mod => {
                        return Ok(match ty {
                            DataType::I32 => Some(self
                                .builder
                                .build_int_signed_rem(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "mod")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::I64 => Some(self
                                .builder
                                .build_int_signed_rem(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "mod")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::U32 => Some(self
                                .builder
                                .build_int_signed_rem(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "mod")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::U64 => Some(self
                                .builder
                                .build_int_signed_rem(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "mod")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::F32 => Some(self
                                .builder
                                .build_float_rem(l.expect("Expected value, found Unit").into_float_value(), r.expect("Expected value, found Unit").into_float_value(), "mod")
                                .unwrap()
                                .as_basic_value_enum()),
                            DataType::F64 => Some(self
                                .builder
                                .build_float_rem(l.expect("Expected value, found Unit").into_float_value(), r.expect("Expected value, found Unit").into_float_value(), "mod")
                                .unwrap()
                                .as_basic_value_enum()),

                            _ => unimplemented!(),
                        });
                    }

                    BinaryOp::And => {
                        return Ok(Some(self
                            .builder
                            .build_and(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "and")
                            .unwrap()
                            .as_basic_value_enum()));
                    }

                    BinaryOp::Or => {
                        return Ok(Some(self
                            .builder
                            .build_or(l.expect("Expected value, found Unit").into_int_value(), r.expect("Expected value, found Unit").into_int_value(), "or")
                            .unwrap()
                            .as_basic_value_enum()));
                    }

                    BinaryOp::Lesser => match ty {
                        DataType::I32 => {
                            let cmp = self
                                .builder
                                .build_int_compare(
                                    IntPredicate::SLT,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "lt",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::I64 => {
                            let cmp = self
                                .builder
                                .build_int_compare(
                                    IntPredicate::SLT,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "lt",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::U32 => {
                            let cmp = Some(self
                                .builder
                                .build_int_compare(
                                    IntPredicate::SLT,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "lt",
                                )
                                .unwrap());
                            Ok(self
                                .builder
                                .build_int_z_extend(cmp.unwrap(), self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()).map(Some)
                        }
                        DataType::U64 => {
                            let cmp = self
                                .builder
                                .build_int_compare(
                                    IntPredicate::SLT,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "lt",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::F32 => {
                            let cmp = self
                                .builder
                                .build_float_compare(
                                    FloatPredicate::OLT,
                                    l.expect("Expected value, found Unit").into_float_value(),
                                    r.expect("Expected value, found Unit").into_float_value(),
                                    "lt",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::F64 => {
                            let cmp = self
                                .builder
                                .build_float_compare(
                                    FloatPredicate::OLT,
                                    l.expect("Expected value, found Unit").into_float_value(),
                                    r.expect("Expected value, found Unit").into_float_value(),
                                    "lt",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }

                        _ => unimplemented!(),
                    },
                    BinaryOp::Greater => match ty {
                        DataType::I32 => {
                            let cmp = self
                                .builder
                                .build_int_compare(
                                    IntPredicate::SGT,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "gt",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::I64 => {
                            let cmp = self
                                .builder
                                .build_int_compare(
                                    IntPredicate::SGT,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "gt",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::U32 => {
                            let cmp = self
                                .builder
                                .build_int_compare(
                                    IntPredicate::SGT,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "gt",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::U64 => {
                            let cmp = self
                                .builder
                                .build_int_compare(
                                    IntPredicate::SGT,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "gt",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::F32 => {
                            let cmp = self
                                .builder
                                .build_float_compare(
                                    FloatPredicate::OGT,
                                    l.expect("Expected value, found Unit").into_float_value(),
                                    r.expect("Expected value, found Unit").into_float_value(),
                                    "gt",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::F64 => {
                            let cmp = self
                                .builder
                                .build_float_compare(
                                    FloatPredicate::OGT,
                                    l.expect("Expected value, found Unit").into_float_value(),
                                    r.expect("Expected value, found Unit").into_float_value(),
                                    "gt",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }

                        _ => unimplemented!(),
                    },
                    BinaryOp::LesserEqual => match ty {
                        DataType::I32 => {
                            let cmp = self
                                .builder
                                .build_int_compare(
                                    IntPredicate::SLE,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "le",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::I64 => {
                            let cmp = self
                                .builder
                                .build_int_compare(
                                    IntPredicate::SLE,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "le",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::U32 => {
                            let cmp = self
                                .builder
                                .build_int_compare(
                                    IntPredicate::SLE,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "le",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::U64 => {
                            let cmp = self
                                .builder
                                .build_int_compare(
                                    IntPredicate::SLE,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "le",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::F32 => {
                            let cmp = self
                                .builder
                                .build_float_compare(
                                    FloatPredicate::OLE,
                                    l.expect("Expected value, found Unit").into_float_value(),
                                    r.expect("Expected value, found Unit").into_float_value(),
                                    "le",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::F64 => {
                            let cmp = self
                                .builder
                                .build_float_compare(
                                    FloatPredicate::OLE,
                                    l.expect("Expected value, found Unit").into_float_value(),
                                    r.expect("Expected value, found Unit").into_float_value(),
                                    "le",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }

                        _ => unimplemented!(),
                    },
                    BinaryOp::GreaterEqual => match ty {
                        DataType::I32 => {
                            let cmp = self
                                .builder
                                .build_int_compare(
                                    IntPredicate::SGT,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "ge",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::I64 => {
                            let cmp = self
                                .builder
                                .build_int_compare(
                                    IntPredicate::SGT,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "ge",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::U32 => {
                            let cmp = self
                                .builder
                                .build_int_compare(
                                    IntPredicate::SGT,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "ge",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::U64 => {
                            let cmp = self
                                .builder
                                .build_int_compare(
                                    IntPredicate::SGT,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "ge",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::F32 => {
                            let cmp = self
                                .builder
                                .build_float_compare(
                                    FloatPredicate::OGE,
                                    l.expect("Expected value, found Unit").into_float_value(),
                                    r.expect("Expected value, found Unit").into_float_value(),
                                    "ge",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }
                        DataType::F64 => {
                            let cmp = self
                                .builder
                                .build_float_compare(
                                    FloatPredicate::OGE,
                                    l.expect("Expected value, found Unit").into_float_value(),
                                    r.expect("Expected value, found Unit").into_float_value(),
                                    "ge",
                                )
                                .unwrap();
                            Ok(Some(self
                                .builder
                                .build_int_z_extend(cmp, self.context.i64_type(), "ext")
                                .unwrap()
                                .as_basic_value_enum()))
                        }

                        _ => unimplemented!(),
                    },
                    BinaryOp::EqualEqual => {
                        let cmp = match ty {
                            DataType::I32 => self
                                .builder
                                .build_int_compare(
                                    IntPredicate::EQ,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "eq",
                                )
                                .unwrap()
                                .as_basic_value_enum(),
                            DataType::I64 => self
                                .builder
                                .build_int_compare(
                                    IntPredicate::EQ,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "eq",
                                )
                                .unwrap()
                                .as_basic_value_enum(),
                            DataType::U32 => self
                                .builder
                                .build_int_compare(
                                    IntPredicate::EQ,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "eq",
                                )
                                .unwrap()
                                .as_basic_value_enum(),
                            DataType::U64 => self
                                .builder
                                .build_int_compare(
                                    IntPredicate::EQ,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "eq",
                                )
                                .unwrap()
                                .as_basic_value_enum(),
                            DataType::F32 => self
                                .builder
                                .build_float_compare(
                                    FloatPredicate::OEQ,
                                    l.expect("Expected value, found Unit").into_float_value(),
                                    r.expect("Expected value, found Unit").into_float_value(),
                                    "eq",
                                )
                                .unwrap()
                                .as_basic_value_enum(),
                            DataType::F64 => self
                                .builder
                                .build_float_compare(
                                    FloatPredicate::OEQ,
                                    l.expect("Expected value, found Unit").into_float_value(),
                                    r.expect("Expected value, found Unit").into_float_value(),
                                    "eq",
                                )
                                .unwrap()
                                .as_basic_value_enum(),

                            // Return Boolean instantly due to type mismatch between
                            // other types and boolean
                            DataType::Boolean => self
                                .builder
                                .build_int_compare(
                                    IntPredicate::EQ,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "eq",
                                )
                                .unwrap()
                                .as_basic_value_enum(),

                            DataType::Str => {
                                let strcmp_fn = self.get_or_create_runtime_function(
                                    "pine_strcmp",
                                    BasicTypeEnum::IntType(self.context.bool_type()),
                                    &[
                                        self.context.ptr_type(AddressSpace::default()).into(),
                                        self.context.ptr_type(AddressSpace::default()).into(),
                                    ],
                                );
                                let call = self
                                    .builder
                                    .build_call(strcmp_fn, &[l.expect("Expected value, found Unit").into(), r.expect("Expected value, found Unit").into()], "")
                                    .unwrap();

                                call.try_as_basic_value()
                                    .unwrap_basic()
                                    .into_int_value()
                                    .as_basic_value_enum()
                            }

                            _ => unimplemented!("equality for {}", ty.to_str()),
                        };

                        match expected.unwrap() {
                            DataType::U32 => Ok(self
                                .builder
                                .build_int_z_extend(
                                    cmp.into_int_value(),
                                    self.context.i32_type(),
                                    "ext",
                                )
                                .unwrap()
                                .as_basic_value_enum()).map(Some),
                            DataType::U64 => Ok(self
                                .builder
                                .build_int_z_extend(
                                    cmp.into_int_value(),
                                    self.context.i64_type(),
                                    "ext",
                                )
                                .unwrap()
                                .as_basic_value_enum()).map(Some),
                            DataType::I32 => Ok(self
                                .builder
                                .build_int_z_extend(
                                    cmp.into_int_value(),
                                    self.context.i32_type(),
                                    "ext",
                                )
                                .unwrap()
                                .as_basic_value_enum()).map(Some),
                            DataType::I64 => Ok(self
                                .builder
                                .build_int_z_extend(
                                    cmp.into_int_value(),
                                    self.context.i64_type(),
                                    "ext",
                                )
                                .unwrap()
                                .as_basic_value_enum()).map(Some),
                            DataType::F32 => Ok(self
                                .builder
                                .build_float_ext(
                                    cmp.into_float_value(),
                                    self.context.f32_type(),
                                    "ext",
                                )
                                .unwrap()
                                .as_basic_value_enum()).map(Some),
                            DataType::F64 => Ok(self
                                .builder
                                .build_float_ext(
                                    cmp.into_float_value(),
                                    self.context.f64_type(),
                                    "ext",
                                )
                                .unwrap()
                                .as_basic_value_enum()).map(Some),
                            DataType::Boolean => Ok(self
                                .builder
                                .build_int_z_extend(
                                    cmp.into_int_value(),
                                    self.context.bool_type(),
                                    "ext",
                                )
                                .unwrap()
                                .as_basic_value_enum()).map(Some),

                            _ => unimplemented!(),
                        }
                    }
                    BinaryOp::NotEqual => {
                        let cmp = match ty {
                            DataType::I32 => self
                                .builder
                                .build_int_compare(
                                    IntPredicate::NE,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "ne",
                                )
                                .unwrap()
                                .as_basic_value_enum(),
                            DataType::I64 => self
                                .builder
                                .build_int_compare(
                                    IntPredicate::NE,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "ne",
                                )
                                .unwrap()
                                .as_basic_value_enum(),
                            DataType::U32 => self
                                .builder
                                .build_int_compare(
                                    IntPredicate::NE,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "ne",
                                )
                                .unwrap()
                                .as_basic_value_enum(),
                            DataType::U64 => self
                                .builder
                                .build_int_compare(
                                    IntPredicate::NE,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "ne",
                                )
                                .unwrap()
                                .as_basic_value_enum(),
                            DataType::F32 => self
                                .builder
                                .build_float_compare(
                                    FloatPredicate::OEQ,
                                    l.expect("Expected value, found Unit").into_float_value(),
                                    r.expect("Expected value, found Unit").into_float_value(),
                                    "ne",
                                )
                                .unwrap()
                                .as_basic_value_enum(),
                            DataType::F64 => self
                                .builder
                                .build_float_compare(
                                    FloatPredicate::OEQ,
                                    l.expect("Expected value, found Unit").into_float_value(),
                                    r.expect("Expected value, found Unit").into_float_value(),
                                    "ne",
                                )
                                .unwrap()
                                .as_basic_value_enum(),

                            // Return Boolean instantly due to type mismatch between
                            // other types and boolean
                            DataType::Boolean => self
                                .builder
                                .build_int_compare(
                                    IntPredicate::NE,
                                    l.expect("Expected value, found Unit").into_int_value(),
                                    r.expect("Expected value, found Unit").into_int_value(),
                                    "ne",
                                )
                                .unwrap()
                                .as_basic_value_enum(),

                            DataType::Str => {
                                let strcmp_fn = self.get_or_create_runtime_function(
                                    "pine_strcmp_ne",
                                    BasicTypeEnum::IntType(self.context.bool_type()),
                                    &[
                                        self.context.ptr_type(AddressSpace::default()).into(),
                                        self.context.ptr_type(AddressSpace::default()).into(),
                                    ],
                                );
                                let call = self
                                    .builder
                                    .build_call(strcmp_fn, &[l.expect("Expected value, found Unit").into(), r.expect("Expected value, found Unit").into()], "")
                                    .unwrap();

                                call.try_as_basic_value()
                                    .unwrap_basic()
                                    .into_int_value()
                                    .as_basic_value_enum()
                            }

                            _ => unimplemented!(),
                        };

                        match expected.unwrap() {
                            DataType::U32 => Ok(self
                                .builder
                                .build_int_z_extend(
                                    cmp.into_int_value(),
                                    self.context.i32_type(),
                                    "ext",
                                )
                                .unwrap()
                                .as_basic_value_enum()).map(Some),
                            DataType::U64 => Ok(self
                                .builder
                                .build_int_z_extend(
                                    cmp.into_int_value(),
                                    self.context.i64_type(),
                                    "ext",
                                )
                                .unwrap()
                                .as_basic_value_enum()).map(Some),
                            DataType::I32 => Ok(self
                                .builder
                                .build_int_z_extend(
                                    cmp.into_int_value(),
                                    self.context.i32_type(),
                                    "ext",
                                )
                                .unwrap()
                                .as_basic_value_enum()).map(Some),
                            DataType::I64 => Ok(self
                                .builder
                                .build_int_z_extend(
                                    cmp.into_int_value(),
                                    self.context.i64_type(),
                                    "ext",
                                )
                                .unwrap()
                                .as_basic_value_enum()).map(Some),
                            DataType::F32 => Ok(self
                                .builder
                                .build_float_ext(
                                    cmp.into_float_value(),
                                    self.context.f32_type(),
                                    "ext",
                                )
                                .unwrap()
                                .as_basic_value_enum()).map(Some),
                            DataType::F64 => Ok(self
                                .builder
                                .build_float_ext(
                                    cmp.into_float_value(),
                                    self.context.f64_type(),
                                    "ext",
                                )
                                .unwrap()
                                .as_basic_value_enum()).map(Some),
                            DataType::Boolean => Ok(self
                                .builder
                                .build_int_z_extend(
                                    cmp.into_int_value(),
                                    self.context.bool_type(),
                                    "ext",
                                )
                                .unwrap()
                                .as_basic_value_enum()).map(Some),

                            _ => unimplemented!(),
                        }
                    }
                }
            }

            Expr::Grouping(expr) => {
                let value = self.compile_expression(expr.expr, Some(expr.ty))?;
                return Ok(value);
            }

            Expr::FunctionCall { callee, args, name } => {
                // TODO resolve callee
                //let callee = self.compile_expression(callee.expr, Some(callee.ty))?;

                //let function = if self.is_runtime_function(&name) {
                //    self.get_or_create_runtime_function(
                //        self.get_runtime_abi_name(&name),
                //        BasicTypeEnum::IntType(self.context.i32_type()),
                //        &[ self.context.ptr_type(AddressSpace::default()).into()] )
                //} else {
                let function = {
                    if self.check_is_function_alien(&name).is_some() {
                        self.get_function(&name)
                            .unwrap()
                            .value
                    } else {
                        self
                            //.functions
                            //.get(&name)
                            .get_function(
                                &self.heirarchial_fn_name(&self.namespace, &name),
                            )
                            .cloned()
                            .ok_or_else(|| self.compilation_error(format!("Undefined function: {}", name)))?
                            .value
                    }
                };

                let arg_values: Vec<BasicMetadataValueEnum> = args
                    .iter()
                    .map(|a| {
                        self.compile_expression(a.expr.clone(), Some(a.ty.clone()))
                            .map(|v| v.unwrap().into())
                    })
                    .collect::<Result<_, _>>()?;

                let call = self
                    .builder
                    .build_call(function, &arg_values, "call")
                    .unwrap();

                Ok(call
                    .try_as_basic_value()
                    .basic()
                    .map(|value| value.as_basic_value_enum()))
            }

            Expr::MethodCall {
                call_namespace,
                callee,
                args,
            } => {
                let module_name = call_namespace.first().unwrap().clone();
                let name = call_namespace.last().unwrap().clone();
                if self.imports.get(&module_name).is_none() {
                    return Err(self.compilation_error(format!("Could not find {} in this scope.", module_name)));
                }

                let module_namespace = self.imports.get(&module_name).unwrap();
                let func_type = if module_namespace.get_import(&name).is_none() {
                    return Err(self.compilation_error(format!(
                        "Could not find {} in this {}'s scope.",
                        name, module_name
                    )));
                } else {
                    module_namespace.get_import(&name).unwrap().clone()
                };

                if let DataType::Function { params, ret_type } = func_type {
                    // Declare the function on demand
                    let function =
                        if self.functions.contains_key(&self.heirarchial_fn_name(
                                &module_namespace.get_namespace(),
                                &name,
                            )) {
                            self.get_function(&self.heirarchial_fn_name(
                                    &module_namespace.get_namespace(),
                                    &name,
                            ))
                            .unwrap()
                            .value
                        } else {
                            self.declare_function_llvm(
                                &self.heirarchial_fn_name(
                                    &module_namespace.get_namespace(),
                                    &name,
                                ),
                                &params,
                                &ret_type,
                                // I don't think there can be ffi methods
                                false,
                            ).map_err(|err| self.compilation_error(err))?
                        };

                    let arg_values: Vec<BasicMetadataValueEnum> = args
                        .iter()
                        .map(|a| {
                            self.compile_expression(a.expr.clone(), Some(a.ty.clone()))
                                .map(|v| v.unwrap().into())
                        })
                        .collect::<Result<_, _>>()?;

                    let call = self
                        .builder
                        .build_call(function, &arg_values, "call")
                        .unwrap();

                    Ok(call
                        .try_as_basic_value()
                        .basic()
                        .map(|value| value.as_basic_value_enum()))

                } else {
                    return Err(self.compilation_error(format!("Trying to call a non function type: {}", name)));
                }
            }

            Expr::If {
                condition,
                if_block,
                else_block,
            } => {
                let condition_val =
                    self.compile_expression(condition.expr.clone(), Some(condition.ty.clone()))?;
                // Build i1 for branching
                let cond_bool = self
                    .builder
                    .build_int_truncate(
                        condition_val.unwrap().into_int_value(),
                        self.context.bool_type(),
                        "cond",
                    )
                    .unwrap();

                let function = self.current_fn.as_ref().unwrap();
                let then_bb = self.context.append_basic_block(function.value, "then");
                let else_bb = self.context.append_basic_block(function.value, "else");
                let merge_bb = self.context.append_basic_block(function.value, "merge");

                self.builder
                    .build_conditional_branch(cond_bool, then_bb, else_bb)
                    .unwrap();

                // Then block
                self.builder.position_at_end(then_bb);
                let mut then_val: Option<BasicValueEnum<'ctx>> = None;

                let mut first_return = true;
                for stmt in if_block {
                    if let Some(val) = self.compile_statement(&stmt, None)? {
                        // Should be safe ig
                        //
                        // Only assign type when there is a
                        // return statement in the block 
                        // otherwise the type must be unit (left as None)
                        then_val = match stmt {
                            Statement::Return(_) => {
                                if first_return {
                                    first_return = false;
                                    Some(val)
                                } else {
                                    then_val
                                }
                            },
                            _ => then_val,
                        }
                    }
                }

                let then_end = self.builder.get_insert_block().unwrap();
                let then_has_terminator = then_end.get_terminator().is_some();

                if !then_has_terminator {
                    // Go to merge block because there is no terminator in if block
                    self.builder.build_unconditional_branch(merge_bb).unwrap();
                }

                // Else block
                self.builder.position_at_end(else_bb);
                let mut else_val: Option<BasicValueEnum<'ctx>> = None;

                if else_block.is_some() {
                    first_return = true;
                    for stmt in else_block.unwrap() {
                        if let Some(val) = self.compile_statement(&stmt, None)? {
                            // Only assign type when there is a
                            // return statement in the block 
                            // otherwise the type must be unit (left as None)
                            else_val = match stmt {
                                Statement::Return(_) => {
                                    if first_return {
                                        first_return = false;
                                        Some(val)
                                    } else {
                                        else_val
                                    }
                                }
                                _ => else_val
                            }
                        }
                    }
                }

                let else_end = self.builder.get_insert_block().unwrap();
                let else_has_terminator = else_end.get_terminator().is_some();

                if !else_has_terminator {
                    self.builder.build_unconditional_branch(merge_bb).unwrap();
                }

                // Merge only if one of the branch reaches it
                // if none then delete the merge block

                if then_has_terminator && else_has_terminator {
                    // Both branches return/terminate, merge block is unreachable
                    // Remove it and return a dummy value
                    unsafe {
                        merge_bb.delete().unwrap();
                    }
                    // Return a dummy value - the actual return happened in the branches
                    return Ok(None);

                } else if then_val.is_none() && else_val.is_none() { // Incase both branches return
                                                                     // Unit (when the last
                                                                     // statement calls a unit
                                                                     // function or is variable assignment)
                    self.builder.position_at_end(merge_bb);
                    return Ok(None);
                } else {
                    self.builder.position_at_end(merge_bb);

                    let phi_ty = then_val.unwrap().get_type();
                    assert_eq!(then_val.unwrap().get_type(), else_val.unwrap().get_type());

                    let phi = self.builder.build_phi(phi_ty, "phi").unwrap();

                    if !then_has_terminator {
                        phi.add_incoming(&[(&then_val.unwrap(), then_end)]);
                    }

                    if !else_has_terminator {
                        phi.add_incoming(&[(&else_val.unwrap(), else_end)]);
                    }

                    return Ok(Some(phi.as_basic_value()));
                }
            }

            Expr::While { condition, body } => {
                let function = self.current_fn.as_ref().unwrap();
                let cond_bb = self
                    .context
                    .append_basic_block(function.value, "while_cond");
                let body_bb = self
                    .context
                    .append_basic_block(function.value, "while_body");
                let end_bb = self.context.append_basic_block(function.value, "while_end");

                // save the loop controls for future use by continue or break
                self.loop_stack.push((cond_bb, end_bb));

                self.builder.build_unconditional_branch(cond_bb).unwrap();

                self.builder.position_at_end(cond_bb);

                let cond_value =
                    self.compile_expression(condition.expr.clone(), Some(condition.ty))?;
                let cond_bool = self
                    .builder
                    .build_int_truncate(
                        cond_value.unwrap().into_int_value(),
                        self.context.bool_type(),
                        "cond",
                    )
                    .unwrap();

                self.builder
                    .build_conditional_branch(cond_bool, body_bb, end_bb)
                    .unwrap();

                self.builder.position_at_end(body_bb);

                for stmt in body {
                    self.compile_statement(&stmt, None)?;
                }

                // Check if there are any terminators at the end of the while block
                // if not then unconditionally go to the condition to continue the loop
                if self
                    .builder
                    .get_insert_block()
                    .unwrap()
                    .get_terminator()
                    .is_none()
                {
                    self.builder.build_unconditional_branch(cond_bb).unwrap();
                }

                self.loop_stack.pop();

                // End
                self.builder.position_at_end(end_bb);
                Ok(Some(self
                    .context
                    .i64_type()
                    .const_int(0, false)
                    .as_basic_value_enum()))
            },

            Expr::Cast{expr: inner, target_type}=> {
                let from_type = inner.ty;
                let value = self.compile_expression(inner.expr, Some(from_type.clone()))?
                    .ok_or(self.compilation_error("Expected value, found Unit".into()))?;

                let result = self.change_to_llvm_type(from_type, target_type, value).map_err(|err| self.compilation_error(err))?;

                Ok(Some(result))
            },
        }
    }

    fn compile_value(
        &mut self,
        lit: Literal,
        expected: Option<DataType>,
    ) -> Result<BasicValueEnum<'ctx>, CompilationError> {
        match lit {
            Literal::Number(n) => {
                let ty = expected.unwrap_or(DataType::I32);

                match ty {
                    DataType::I32 => Ok(self.context.i32_type()
                        .const_int(n as u64, true).into()),

                    DataType::I64 => Ok(self.context.i64_type()
                        .const_int(n as u64, true).into()),

                    DataType::U32 => Ok(self.context.i32_type()
                        .const_int(n as u64, false).into()),

                    DataType::U64 => Ok(self.context.i64_type()
                        .const_int(n as u64, false).into()),

                    _ => Err(self.compilation_error(format!("Invalid integer literal type: {}", ty.to_str()))),
                }

            }
            Literal::Float(n) => {
                if expected.is_none() {
                    return Ok(self
                        .context
                        .f64_type()
                        .const_float(n as f64)
                        .as_basic_value_enum());
                }
                return Ok(match expected.unwrap() {
                    DataType::F32 => self
                        .context
                        .f32_type()
                        .const_float(n as f64)
                        .as_basic_value_enum(),

                    DataType::F64 => self
                        .context
                        .f64_type()
                        .const_float(n as f64)
                        .as_basic_value_enum(),
                    _ => unreachable!(),
                });
            }
            Literal::Boolean(b) => Ok(self.context.bool_type().const_int(b as u64, false).into()),

            Literal::String(str) => {
                let global =
                    unsafe { self.builder.build_global_string(&str, "const_str").unwrap() };

                global.set_constant(true);

                let zero = self.context.i32_type().const_zero();

                let str_ptr = unsafe {
                    self.builder
                        .build_gep(
                            global.get_value_type().into_array_type(),
                            global.as_pointer_value(),
                            &[zero, zero],
                            "str_ptr",
                        )
                        .unwrap()
                };

                Ok(str_ptr.as_basic_value_enum())
            }
            _ => unimplemented!(),
        }
    }
}


impl<'ctx> CodeGen<'ctx> {
    pub fn change_to_llvm_type(
        &mut self,
        from_type: DataType,
        to_type: DataType,
        value: BasicValueEnum<'ctx>,
    ) -> Result<BasicValueEnum<'ctx>, String> {
        let result = match (&from_type, &to_type) {
            // Integer widening / narrowing
            (DataType::I32, DataType::I64) => {
                self.builder.build_int_s_extend(
                    value.into_int_value(),
                    self.context.i64_type(),
                    "cast",
                ).map_err(|err| err.to_string())?.as_basic_value_enum()
            }

            (DataType::I64, DataType::I32) => {
                self.builder.build_int_truncate(
                    value.into_int_value(),
                    self.context.i32_type(),
                    "cast",
                ).map_err(|err| err.to_string())?.as_basic_value_enum()
            }

            // Integer to float
            (DataType::I32, DataType::F32) => {
                self.builder.build_signed_int_to_float(
                    value.into_int_value(),
                    self.context.f32_type(),
                    "cast",
                ).map_err(|err| err.to_string())?.as_basic_value_enum()
            }

            (DataType::I32, DataType::F64) => {
                self.builder.build_signed_int_to_float(
                    value.into_int_value(),
                    self.context.f64_type(),
                    "cast",
                ).map_err(|err| err.to_string())?.as_basic_value_enum()
            }

            // Float widening / narrowing
            (DataType::F32, DataType::F64) => {
                self.builder.build_float_ext(
                    value.into_float_value(),
                    self.context.f64_type(),
                    "cast",
                ).map_err(|err| err.to_string())?.as_basic_value_enum()
            }

            (DataType::F32, DataType::I32) => {
                self.builder.build_float_to_signed_int(
                    value.into_float_value(),
                    self.context.i32_type(),
                    "cast",
                )
                .map_err(|err| err.to_string())?
                .as_basic_value_enum()
            }

            (DataType::F64, DataType::F32) => {
                self.builder.build_float_trunc(
                    value.into_float_value(),
                    self.context.f32_type(),
                    "cast",
                ).map_err(|err| err.to_string())?.as_basic_value_enum()
            }

            // Same type
            (from, to) if from == to => value,

            _ => return Err(format!(
                "Unsupported cast: {} to {}",
                from_type.to_str(),
                to_type.to_str()
            )),
        };

        Ok(result)
    }
}

impl<'ctx> CodeGen<'ctx> {
    pub fn get_all_imports(&mut self, cgen_modules: &mut CodeGenModules) {}
}

impl<'ctx> CodeGen<'ctx> {
    fn declare_alien_function(&mut self, aliendef: ast::AlienDefinition) {
        let fn_name = &aliendef.fn_name;
        let mut input: Vec<(String, DataType)> = Vec::new();
        let ret_type = aliendef.ret_type.clone();

        for arg in &aliendef.fn_arguments {
            input.push((arg.0.clone(), arg.1.clone()))
        }

        self.declare_function_llvm(
            &fn_name,
            input.as_slice(),
            &ret_type,
            true,
        )
        .unwrap();
    }

    fn declare_function(&mut self, fndef: ast::FunctionDefinition) {
        let fn_name = &fndef.fn_name.lexeme;
        let mut input: Vec<(String, DataType)> = Vec::new();
        let ret_type = fndef.ret_type.clone();

        for arg in &fndef.fn_arguments {
            input.push((arg.0.clone(), arg.1.clone()))
        }

        self.declare_function_llvm(
            &self.heirarchial_fn_name(&self.namespace, fn_name),
            input.as_slice(),
            &ret_type,
            false,
        )
        .unwrap();
    }

    fn declare_function_llvm(
        &mut self,
        name: &str,
        params: &[(String, DataType)],
        return_type: &DataType,
        is_alien: bool,
    ) -> Result<FunctionValue<'ctx>, String> {
        let param_types: Vec<BasicMetadataTypeEnum> = params
            .iter()
            .map(|(_, t)| self.llvm_type(t).unwrap().into())
            .collect();


        // Get the return type
        // handle unit type separately
        let ret_type = match return_type {
            DataType::Unit => self.context.void_type().fn_type(&param_types, false),
            _ => self.llvm_type(return_type)?.fn_type(&param_types, false),
        };


        let mut arguments = Vec::new();
        for argument in params {
            arguments.push(argument.1.clone());
        }

        // It was done separately before the fn_type variable and
        // ret_type variable and Then I changed ret_type variable to handle
        // DataType::Unit case separately then the type of it changed
        // which made fn_type and ret_type same. Idk if this is correct
        let fn_type = ret_type;
        let function = self.module.add_function(name, fn_type, None);

        // Set the parameter name for the function arguments
        for (i, (param_name, _)) in params.iter().enumerate() {
            function
                .get_nth_param(i as u32)
                .unwrap()
                .set_name(param_name);
        }

        self.functions.insert(
            name.to_string(),
            Function {
                name: name.to_string(),
                datatype: return_type.clone(),
                arguments: arguments,
                value: function,
                is_alien,
            },
        );

        Ok(function)
    }

    fn get_function(&self, name: &str) -> Option<&Function<'ctx>> {
        return self.functions.get(name)
    }

    fn create_entry_block_alloca(
        &self,
        function: &FunctionValue<'ctx>,
        name: &str,
        ty: &DataType,
    ) -> Result<(PointerValue<'ctx>, BasicTypeEnum<'ctx>), String> {
        let builder = self.context.create_builder();
        let entry = function.get_first_basic_block().unwrap();

        match entry.get_first_instruction() {
            Some(instr) => builder.position_before(&instr),
            None => builder.position_at_end(entry),
        }

        let llvm_type = self.llvm_type(ty).unwrap();
        Ok((
            builder.build_alloca(llvm_type, name).unwrap(),
            match ty {
                DataType::I32 => llvm_type.into_int_type().as_basic_type_enum(),
                DataType::I64 => llvm_type.into_int_type().as_basic_type_enum(),
                DataType::U32 => llvm_type.into_int_type().as_basic_type_enum(),
                DataType::U64 => llvm_type.into_int_type().as_basic_type_enum(),
                DataType::F32 => llvm_type.into_float_type().as_basic_type_enum(),
                DataType::F64 => llvm_type.into_float_type().as_basic_type_enum(),
                DataType::Boolean => llvm_type.into_int_type().as_basic_type_enum(),
                DataType::Str => llvm_type.into_pointer_type().as_basic_type_enum(),

                _ => unimplemented!(),
            },
        ))
    }
}

impl<'ctx> CodeGen<'ctx> {
    #[inline]
    fn get_basic_type(&self, datatype: DataType) -> BasicTypeEnum<'ctx> {
        match datatype {
            DataType::I32 => self.context.i32_type().into(),
            DataType::I64 => self.context.i64_type().into(),
            DataType::U32 => self.context.i32_type().into(),
            DataType::U64 => self.context.i64_type().into(),
            DataType::F32 => self.context.f32_type().into(),
            DataType::F64 => self.context.f64_type().into(),
            DataType::Boolean => self.context.bool_type().into(),
            DataType::Str | DataType::Pointer(_) => {
                self.context.ptr_type(AddressSpace::default()).into()
            }
            DataType::Unit => {
                panic!("Unit is not a basic LLVM type; use void_type()")
            }
            _ => unimplemented!("Unsupported type: {}", datatype.to_str()),
        }
    }

    fn get_fn_type(
        &self,
        datatype: DataType,
        arguments: &[BasicMetadataTypeEnum<'ctx>],
        is_var_args: bool,
    ) -> FunctionType<'ctx> {
        todo!();
    }

    fn llvm_type(&self, typ: &DataType) -> Result<BasicTypeEnum<'ctx>, String> {
        match typ {
            DataType::I32 => return Ok(self.context.i32_type().into()),
            DataType::I64 => Ok(self.context.i64_type().into()),
            DataType::U32 => Ok(self.context.i32_type().into()),
            DataType::U64 => Ok(self.context.i32_type().into()),
            DataType::F32 => Ok(self.context.f32_type().into()),
            DataType::F64 => Ok(self.context.f64_type().into()),
            DataType::Boolean => Ok(self.context.bool_type().into()),
            DataType::Str => Ok(self.context.ptr_type(AddressSpace::default()).into()),
            DataType::Pointer(_) => Ok(self.context.ptr_type(AddressSpace::default()).into()),
            _ => unimplemented!("{}", format!("{} is not implemented", typ.to_str())),
        }
    }
}


impl<'ctx> CodeGen<'ctx> {
    fn get_or_create_runtime_function(
        &mut self,
        fn_name: &str,
        ret_type: BasicTypeEnum<'ctx>,
        param_types: &[BasicMetadataTypeEnum<'ctx>],
    ) -> FunctionValue<'ctx> {
        return self.module.get_function(fn_name).unwrap_or_else(|| {
            let fn_type = ret_type.fn_type(param_types, false);
            self.module.add_function(fn_name, fn_type, None)
        });
    }

    fn is_runtime_function(&self, name: &str) -> bool {
        return INBUILT_FUNCTIONS.contains(&name);
    }

    fn get_runtime_abi_name(&self, name: &str) -> &'static str {
        // Get the c abi name for inbuilt functions
        // print -> pine_print -> c fn call
        INBUILT_FUNCTIONS_TO_ABI[INBUILT_FUNCTIONS.iter().position(|&x| x == name).unwrap()]
    }

    fn heirarchial_fn_name(&self, parent: &NamespaceType, name: &str) -> String {
        if name == "main" {
            return name.to_string();
        }
        return parent.join("_") + "_" +  name;
    }

    fn check_is_function_alien(&self, name: &str) -> Option<&Function<'ctx>> {
        for (fn_name, func) in self.functions.clone() {
            if fn_name == name && func.is_alien {
                return self.functions.get(name)
            }
        }
        None
    }
}

impl<'ctx> CodeGen<'ctx> {
    fn compilation_error(&self, error_message: String) -> CompilationError {
        CompilationError {
            error: ErrorMsg {
                file_name: self.file_path.to_str().unwrap().into(),
                package_name: self.namespace.iter().last().unwrap().clone(),
                message: error_message,
                line_no: 69,
                column_no: 69,
            },
        }
    }
}

fn get_module_name_from_file(file_name: &str) -> String {
    // todo:
    // fix this. this is not maintainable.
    // lots of hidden bugs
    let file = std::path::Path::new(file_name);
    if file.parent().is_some() && file.parent().unwrap().file_name().is_some() {
        let p = file.parent().unwrap().file_name().unwrap().to_str().unwrap().into();
        return p;
    } else {
        return file.file_stem().unwrap().to_str().unwrap().into();
    }
}
