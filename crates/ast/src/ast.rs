use lexer::lexer::{TokenType, Token};
use package_info::{PackageInfo, PackageInfoState};
use std::convert::From;
use std::collections::HashMap;
use crate::DataType;

// For use in the analyzer for type checking
// Import with namespacing
pub type NamespaceType = Vec<String>;
// String: the top level name for the namespace given E.g use io/pretty -> pretty
pub type TypeEnv = HashMap<String, DataType>;
pub type Imports = HashMap<String, Import>;

#[derive(Debug, Clone)]
pub struct Import {
    // NamespaceType: the full namespace which is resolved: io/pretty
    pub namespace: NamespaceType,
    pub imports: TypeEnv,
}

impl Import {
    fn new(namespace: NamespaceType, imports: TypeEnv) -> Self {
        return Self {
            namespace,
            imports,
        }
    }

    fn insert_import(&mut self, import: TypeEnv) {
        self.imports.extend(import)
    }

    pub fn get_import(&self, name: &String) -> Option<&DataType> {
        self.imports.get(name)
    }

    pub fn get_namespace(&self) -> NamespaceType {
        self.namespace.clone()
    }
}

#[derive(Debug, Clone)]
pub struct Namespace {
    name: String,
    modules: Vec<Module>,
    namespaces: HashMap<String, Namespace>,

    // the information about the package (stored in the pine.toml)
    package_info: PackageInfoState,
}

impl Namespace {
    fn new(name: &str) -> Self {
        Self {
            name: name.into(),
            modules: Vec::new(),
            namespaces: HashMap::new(),

            package_info: PackageInfoState::NotLoaded,
        }
    }

    pub fn get_name(&self) -> String {
        return self.name.clone();
    }

    fn add_module(&mut self, module: Module) {
        self.modules.push(module);
    }

    pub fn get_module(&self, name: &str) -> Option<&Module> {
        for module in self.modules.iter() {
            if module.name == name {
                return Some(module)
            }
        }
        None
    }

    pub fn get_module_mut(&mut self, name: &str) -> Option<&mut Module> {
        for module in self.modules.iter_mut() {
            if module.name == name {
                return Some(module)
            }
        }
        None
    }

    pub fn get_all_modules(&self) -> Vec<Module> {
        return self.modules.clone();
    }

    pub fn get_all_modules_mut(&mut self) -> &mut Vec<Module> {
        return &mut self.modules;
    }

    pub fn get_all_namespaces_mut(&mut self) -> &mut HashMap<String, Namespace> {
        return &mut self.namespaces;
    }

    pub fn get_all_namespaces(&self) -> HashMap<String, Namespace> {
        return self.namespaces.clone();
    }

    pub fn get_namespace(&self, namespace: &Vec<String>) -> Option<Namespace> {
        let names = namespace.iter();

        let mut current = self.clone();

        for name in names {
            current = current.namespaces.get(name)?.clone();
        }

        return Some(current.clone());
    }

    pub fn get_namespace_mut(&mut self, namespace: &Vec<String>) -> Option<&mut Namespace> {
        let names = namespace.iter();

        let mut current = self;
        for name in names {
            current = current.namespaces.get_mut(name)?;
        }

        Some(current)
    }

    pub fn get_module_by_path_mut(&mut self, module_path: &Vec<String>) -> Option<&mut Module> {
        let module_name = module_path.last()?;
        let namespace = &module_path[..module_path.len() - 1].to_vec();
        
        let space = self.get_namespace_mut(namespace)?;
        space.get_module_mut(module_name)
    }
}

#[derive(Debug, Clone)]
pub struct Module {
    pub name: String,
    pub ast: Vec<Statement>,
    // String: Top level namespace name
    pub imports: Imports,
    pub exports: TypeEnv,
    //pub lookup_table: 

    // namespace in which this module is located
    pub namespace: NamespaceType,
}

#[derive(Clone, Debug)]
pub enum ModuleEnum {
    /// All the modules in the current namespace: E.g io/{io.alp, scan.alp}
    Module(Module),
    // All the namespaces in the current namespace E.g io/pretty
    //Namespace(Vec<(String, Box<Vec<ModuleEnum>>)>),
}

#[derive(Debug, Clone)]
pub struct CompilationUnit {
    //use io
    //use io/pretty
    //use io/sync
    //use io/a/b
    root: Namespace,
}

impl CompilationUnit {
    pub fn new() -> Self {
        Self {
            root: Namespace::new("main"),
        }
    }

    pub fn add_module(&mut self, namespace: Vec<String>, module: Module) {
        self.create_namespace(&namespace);
        if let Some(space) = self.get_namespace_mut(namespace.clone()) {
            space.add_module(module)
        } else {
            unreachable!();
        }
    }

    pub fn add_global(&mut self, module: Module) {
        self.root.modules.push(module);
    }

    fn create_namespace(&mut self, namespaces: &Vec<String>) {
        let mut namespace = &mut self.root.namespaces;
        for name in namespaces {
            if !namespace.contains_key(name) {
                namespace.insert(name.clone(), Namespace::new(&name));
            }

            namespace = &mut namespace.get_mut(name).unwrap().namespaces;
        }
    }

    pub fn get_namespace(&self, namespace: Vec<String>) -> Option<Namespace> {
        let mut names = namespace.iter();
        let first = names.next()?;

        let mut current = self.root.namespaces.get(first)?;

        for name in names {
            current = current.namespaces.get(name)?;
        }

        return Some(current.clone());
    }

    pub fn get_namespace_mut(&mut self, namespace: Vec<String>) -> Option<&mut Namespace> {
        let mut names = namespace.iter();
        let first = names.next()?;

        let mut current = self.root.namespaces.get_mut(first)?;

        for name in names {
            current = current.namespaces.get_mut(name)?;
        }

        return Some(current);
    }

    pub fn get_root_namespace_mut(&mut self) -> &mut Namespace {
        return &mut self.root;
    }

    pub fn get_root_namespace(&self) -> Namespace {
        return self.root.clone();
    }

    pub fn get_module(&self, name: &str, namespace: Vec<String>) -> Option<Module> {
        let space = self.get_namespace(namespace)?;
        space.get_module(name).cloned()
    }

    pub fn get_module_mut(&mut self, name: &str, namespace: Vec<String>) -> Option<&mut Module> {
        let space = self.get_namespace_mut(namespace)?;
        space.get_module_mut(name)
    }
}

impl Module {
    pub fn new(name: String,  ast: Vec<Statement>, namespace: NamespaceType) -> Self {
        Self {
            name,
            imports: HashMap::new(),
            exports: TypeEnv::new(),
            ast,

            namespace,
        }
    }

    pub fn add_imports(&mut self, name: String, import: TypeEnv, namespace: NamespaceType) {
        if self.imports.contains_key(&name) {
            self.imports
                .get_mut(&name)
                .unwrap()
                .insert_import(import);
        } else {
            self.imports.insert(name, Import::new(namespace, import));
        }
    }

    pub fn add_exports(&mut self, exports: TypeEnv) {
        for (key, val) in exports {
            self.exports.insert(key, val);
        }
    }
}

#[derive(Debug)]
pub struct Link {
    // source module name
    // the last element represents module name and the rest are part of namespace
    pub source_mod: NamespaceType,
    // require module name, needs to be vec to resolve namespace
    pub require_mod: NamespaceType,
}

#[derive(Debug, Clone)]
pub enum Statement {
    VariableDeclaration(VarDecl),
    FunctionDefinition(FunctionDefinition),
    // alien fn print(string) -> i23; similar to extern in rust
    AlienDefinition(AlienDefinition),
    Assignment(Assign),
    Import(ImportStmt),
    Return(ReturnStmt),
    Break(BreakStmt),
    Continue(ContinueStmt),
    Expr(TypedExpr),
}

#[derive(Debug, Clone)]
pub struct TypedExpr {
    pub expr: Expr,
    pub ty: DataType,
}

impl TypedExpr {
    pub fn new(expr: Expr, ty: DataType) -> Self {
        Self {
            expr,
            ty,
        }
    }

    pub fn unknown(expr: Expr) -> Self {
        Self {
            expr,
            ty: DataType::Unknown,
        }
    }
}

#[derive(Debug, Clone)]
pub struct ImportStmt {
    pub import_namespace: Vec<String>,
    // TODO: add alias,
    // import a as b
}

#[derive(Debug, Clone)]
pub struct ReturnStmt {
    pub value: Option<TypedExpr>
}

#[derive(Debug, Clone)]
pub struct BreakStmt{
    //not making break expr because it would only be safe for `loop {}` to be expr instead of 
    //while loop because while loop may not even execute and won't produce value
    //pub value: Option<TypedExpr>
}

#[derive(Debug, Clone)]
pub struct ContinueStmt{}

#[derive(Debug, Clone)]
pub struct FunctionDefinition {
    pub fn_name: Token,
    pub ret_type: DataType,
    pub fn_arguments: Vec<(String, DataType)>,
    pub body: Vec<Statement>
}

#[derive(Debug, Clone)]
pub struct AlienDefinition {
    pub abi_name: String,
    pub fn_name: String,
    pub ret_type: DataType,
    pub fn_arguments: Vec<(String, DataType)>,
}

#[derive(Debug, Clone)]
pub struct VarDecl {
    pub name: String,
    pub value: TypedExpr,
    pub data_type: Option<DataType>,
}


#[derive(Debug, Clone)]
pub struct Assign {
    pub name: String,
    pub value: TypedExpr,
}

// TODO: Store token for 
// Accessing lexeme, line, col
#[derive(Debug, Clone)]
pub enum Expr {
    Literal(Literal),
    Unary {
        op: UnaryOp, 
        right: Box<TypedExpr>,
    },
    Binary {
        left: Box<TypedExpr>,
        op: BinaryOp,
        right: Box<TypedExpr>
    },
    Grouping(Box<TypedExpr>),

    Variable {
        name: String,
        tok: Token,
    },

    FunctionCall {
        // Temp. For prototyping
        name: String,
        callee: Box<TypedExpr>,
        args:   Vec<TypedExpr>,
    },

    // Just a single level method call: a.b()
    MethodCall {
        call_namespace: Vec<String>,
        callee: Box<TypedExpr>,
        args:   Vec<TypedExpr>,
    },

    If {
        condition: Box<TypedExpr>,
        if_block: Vec<Statement>,
        else_block: Option<Vec<Statement>>,
    },

    While {
        condition: Box<TypedExpr>,
        body: Vec<Statement>,
    },

    Cast {
        expr: Box<TypedExpr>,
        target_type: DataType,
    },
}

#[derive(Debug, Clone)]
pub enum Literal {
    // TODO: Support more types, be specific
    Number(i64),
    Float(f64),
    String(String),
    Boolean(bool),
    None,
}

#[derive(Debug, Clone)]
pub enum UnaryOp{
    Bang, Minus,
}

impl From<TokenType> for UnaryOp {
    fn from(item: TokenType) -> UnaryOp {
        match item {
            TokenType::Bang => UnaryOp::Bang,
            TokenType::Minus => UnaryOp::Minus,

            _ => panic!("UNREACHABLE: Token escaped parsing checks. Token: {:?}", item),
        }
    }
}

#[derive(Debug, Clone)]
pub enum BinaryOp {
    Plus, Minus,
    Star, Slash, Mod,

    Or, And,

    EqualEqual, NotEqual,
    Greater, GreaterEqual,
    Lesser, LesserEqual,
}


impl From<TokenType> for BinaryOp {
    fn from(item: TokenType) -> BinaryOp {
        match item {
            TokenType::Plus => BinaryOp::Plus,
            TokenType::Minus => BinaryOp::Minus,
            TokenType::Star => BinaryOp::Star,
            TokenType::Slash => BinaryOp::Slash,
            TokenType::Mod  => BinaryOp::Mod,

            TokenType::Or => BinaryOp::Or,
            TokenType::And => BinaryOp::And,

            TokenType::EqualEqual => BinaryOp::EqualEqual,
            TokenType::BangEqual => BinaryOp::NotEqual,
            TokenType::Greater => BinaryOp::Greater,
            TokenType::GreaterEqual => BinaryOp::GreaterEqual,
            TokenType::Lesser => BinaryOp::Lesser,
            TokenType::LesserEqual => BinaryOp::LesserEqual,

            _ => panic!("UNREACHABLE: Token escaped parsing checks. Token: {:?}", item),
        }
    }
}

impl UnaryOp {
    pub fn as_str(self) -> &'static str {
        match self {
            UnaryOp::Bang => "Unary\n!",
            UnaryOp::Minus => "Unary\n-",
        }
    }

    pub fn as_literal(self) -> &'static str {
        match self {
            UnaryOp::Bang => "!",
            UnaryOp::Minus => "-",
        }
    }
}

impl BinaryOp {
    pub fn as_str(self) -> &'static str {
        match self {
            BinaryOp::Plus => "Binary\n+",
					  BinaryOp::Minus => "Binary\n-",
            BinaryOp::Star => "Binary\n*",
					  BinaryOp::Slash => "Binary\n/",
            BinaryOp::Mod => "Binary\n%",
            BinaryOp::Or => "Binary\n% ||",
            BinaryOp::And => "Binary\n% &&",


            BinaryOp::EqualEqual => "Binary\n==",
					  BinaryOp::NotEqual => "Binary\n!=",
            BinaryOp::Greater  => "Binary\n>",
					  BinaryOp::GreaterEqual => "Binary\n>=",
            BinaryOp::Lesser => "Binary\n<",
					  BinaryOp::LesserEqual => "Binary\n<=",
        }
    }

    pub fn as_literal(self) -> &'static str {
        match self {
            BinaryOp::Plus => "+",
					  BinaryOp::Minus => "-",
            BinaryOp::Star => "*",
					  BinaryOp::Slash => "/",
            BinaryOp::Mod   => "%",

            BinaryOp::Or => "||",
            BinaryOp::And => "&&",

            BinaryOp::EqualEqual => "==",
					  BinaryOp::NotEqual => "!=",
            BinaryOp::Greater  => ">",
					  BinaryOp::GreaterEqual => ">=",
            BinaryOp::Lesser => "<",
					  BinaryOp::LesserEqual => "<=",
        }
    }
}

impl Literal {
    fn as_string(self) -> String {
        match self {
            Self::Number(no) => format!("Integer:\n {}", no),
            Self::Float(no) => format!("Float:\n {}", no),
            Self::String(str) => format!("String:\n {}", str),
            Self::None => "Literal:\nNone".to_string(),
            Self::Boolean(boolean) => format!("Boolean: {}", boolean),
        }
    }
}

impl Expr {
    fn as_str(self) -> &'static str {
        match self {
            Expr::Unary{op, right} =>           "Unary",
            Expr::Binary{left, op, right} =>    "Binary",
            Expr::Literal(_lit) =>              "Literal",
            Expr::Grouping(_expr) =>            "Grouping",
            Expr::Variable{..} =>               "Variable",
            Expr::FunctionCall{..} =>           "Function call",
            Expr::MethodCall{..} =>             "Method call",
            Expr::If{..} =>                     "if",
            Expr::While{..} =>                  "while",
            Expr::Cast {..} =>                  "as",
        }
    }
}

#[derive(Debug, Clone)]
pub struct PrintStmt {
    pub expr: Expr,
}


//void dump_dot(Node* root) {
//    size_t index = root - node_pool;
//
//    for (size_t i=0; i<sizeof(root->children) / sizeof(root->children[0]); ++i) {
//        if (root->children[i] != NULL) {
//            size_t child_index = root->children[i] - node_pool;
//            printf("    Node%zu -> Node%zu [label=%c];\n", index, child_index, (char) i);
//            dump_dot(root->children[i]);
//        }
//    }
//}
pub mod ast_printer {
    use crate::ast::Expr;
    use std::path::PathBuf;
    use std::fs::File;
    use utils::{append_to_file, get_file_ptr};

    pub struct Printer {
        out_file: PathBuf,
        file_ptr: File,
        cur_idx: i32,
    }

    impl Printer {
        pub fn new(file: PathBuf) -> Self {
            match get_file_ptr(file.clone()) {
                Ok(f) => Self {
                        out_file: file,
                        file_ptr: f,
                        cur_idx: 0,
                },
                Err(e) => panic!("ERROR: While opening output file: {}", e),
            }
        }

        pub fn generate_dump_dot(&mut self, ast: Expr) {
            let dot_start = "digraph AST {\nrankdir=TB;\nnode [shape=box, style=rounded, fontname=\"Fira Code\"];\n";
            let dot_end = "}";
            if let Err(e) = append_to_file(&mut self.file_ptr, dot_start) {
                eprintln!("Error: Could not append to {:?} due to: {}", self.out_file, e);
            }

            dump_dot(self, ast, self.get_index());

            if let Err(e) = append_to_file(&mut self.file_ptr, dot_end) {
                eprintln!("Error: Could not append to {:?} due to: {}", self.out_file, e);
            }

        }

        fn get_index(&self) -> i32 {
            return self.cur_idx;
        }

        fn next_index(&mut self) -> i32 {
            self.cur_idx += 1;
            return self.cur_idx;
        }

        fn append_output(&mut self, index: i32, child_index: i32, value: &str) {
            let node_string = format!("    Node{} -> Node{} [color=blue, label=\"{}\"];\n", index, child_index, value);
            if let Err(e) = append_to_file(&mut self.file_ptr, node_string.as_str()) {
                eprintln!("Error: Could not append to {:?} due to: \"{}\"", self.out_file, e);
            }
        }
    }

    pub fn dump_dot(printer: &mut Printer, ast: Expr, parent: i32) {
        match ast {
            //Expr::Unary{op, right} => {
            //    let op_idx = printer.next_index();
            //    printer.append_output(parent, op_idx, op.as_str());
            //    dump_dot(printer, *right, op_idx);
            //}
            //Expr::Binary {left, op, right} => {
            //    let op_idx = printer.next_index();
            //    printer.append_output(parent, op_idx, op.as_str());
            //    dump_dot(printer, *left, op_idx);
            //    dump_dot(printer, *right, op_idx);
            //},
            //Expr::Literal(literal) => {
            //    let op_idx = printer.next_index();
            //    printer.append_output(parent, op_idx, &literal.as_string());
            //},
            //Expr::Grouping(expr) => {
            //    let grp_idx = printer.next_index();
            //    let group = (*expr).clone();
            //    let group_str = group.clone().as_str();
            //    printer.append_output(parent, grp_idx, group_str);
            //    dump_dot(printer, group, grp_idx);
            //},
            //
            //Expr::Variable{name, ..} => {
            //    let op_idx = printer.next_index();
            //    printer.append_output(parent, op_idx, &name);
            //}

            _ => unimplemented!(),
        }
    }
}

pub fn namespace_to_string(namespace: &NamespaceType) -> String {
    return namespace.join("/");
}
