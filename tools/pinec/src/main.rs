use std::path::PathBuf;
use std::time::Instant;

use clap::{Args, Subcommand};

use lexer::lexer::{Token, lex};
use parser::parser::Parser;
use analyzer::analyzer::Analyzer;
use codegen::codegen::{CodeGen, CodeGenModules};
use linker::linker;
use package_info::PackageInfo;
use errors::print_errors::{print_error, DisplayError};
use errors::errors::CompilationMsg;

use utils::handle_reading_file;



use clap::Parser as ClapParser;

const PROJECT_ROOT: &str = "main";

/// Pine Compiler
#[derive(ClapParser, Debug)]
#[clap(version)]
struct CMDArgs {
    #[command(subcommand)]
    cmd: Commands,
}

#[derive(Subcommand, Debug)]
enum Commands {
    /// Build the program / artifacts
    Build(BuildArgs),
}

#[derive(Args, Debug)]
struct BuildArgs {
    /// Source file
    #[clap(short = 's', long = "source-file")]
    source_file: PathBuf,

    /// Optional subcommand for build (e.g. `ast`)
    #[command(subcommand)]
    mode: Option<BuildMode>,
}

#[derive(Subcommand, Debug)]
enum BuildMode {
    /// Build the token stream
    Tokens,
    /// Build the AST and write it as a DOT graph
    Ast,
    /// Build the type checked AST
    Analyze,
    /// Build the object file
    Object,
    /// Build the llvm-ir code
    LlvmIr,
}

fn main() {
    let args = CMDArgs::parse();

    match args.cmd {
        Commands::Build(build) => {
            match build.mode {
                None => {
                    // alpherac build -s main.alp
                    compile_program(build.source_file);
                }
                Some(BuildMode::Tokens) => {
                    // alpherac build -s main.alp tokens
                    print_tokens(build.source_file);
                }
                Some(BuildMode::Ast) => {
                    // alpherac build ast -s main.alp output.dot
                    //print_ast_to_dot(build.source_file, output);
                    //alpherac build ast
                    build_ast(build.source_file)
                }
                Some(BuildMode::Analyze) => {
                    // alpherac build -s main.alp analyze
                    build_analyze(build.source_file)
                }
                Some(BuildMode::Object) => {
                    // alpherac build -s main.alp object
                    build_object(build.source_file)
                }
                Some(BuildMode::LlvmIr) => {
                    // alpherac build -s main.alp llvm-ir
                    build_llvm_ir(build.source_file)
                }
            }
        }
    }
}

fn _print_ast_to_dot(source_path: PathBuf, out_file: PathBuf) {
    let source = handle_reading_file(&source_path);
    let tokens = lex(source.as_str());
    //let parent = PathBuf::from(source_path.parent().expect("Unable to find parent for source file"));

    let parent = std::env::current_dir().unwrap();
    let mut parser = Parser::new(tokens, parent);

    //parser.parse("main").unwrap_or_else(|err| panic!("Couldn't parse the program due to: \n{}", err));
    //let mut ast = parser.get_compilation_unit().get_module("main").unwrap().ast.clone();

    unimplemented!();

    //match ast {
    //    Ok(ast) => {
    //        parser.dump_ast(ast, out_file);
    //    }
    //    Err(err) => {
    //        eprintln!("{}", err);
    //    }
    //}
}

fn build_ast(source_path: PathBuf) {
    let source = handle_reading_file(&source_path);
    let tokens = lex(source.as_str());
    //let parent = PathBuf::from(source_path.parent().expect("Unable to find parent for source file"));
    let parent = std::env::current_dir().unwrap();

    //
    // Run the configuration and module picker
    //
    let mut package_info = PackageInfo::load(parent.clone(), source_path.clone()).unwrap();
    //
    //
    //

    let mut parser = Parser::new(tokens, parent);

    let namespace = vec!["main".into()];
    parser
        .parse(PROJECT_ROOT, namespace.clone(), true, &mut package_info)
        .unwrap_or_else(|err| {
            eprintln!("Couldn't parse the program due to: \n{}", err);
            return;
        });

    let ast = parser.get_compilation_unit();

    println!("{:#?}", ast);
}

fn build_analyze(file: PathBuf) {
    let source = handle_reading_file(&file);
    let tokens = lex(source.as_str());
    //let parent = PathBuf::from(
    //    file.parent()
    //        .expect("Unable to find parent for source file"),
    //);
    
    let parent = std::env::current_dir().unwrap();


    //
    // Run the configuration and module picker
    //
    let mut package_info = PackageInfo::load(parent.clone(), file.clone()).unwrap();
    //
    //
    //

    let mut parser = Parser::new(tokens, parent);


    let namespace = vec![PROJECT_ROOT.into()];
    parser
        .parse(PROJECT_ROOT, namespace.clone(), true, &mut package_info)
        .unwrap_or_else(|err| panic!("Couldn't parse the program due to: \n{}", err));

    //let mut ast = parser.get_compilation_unit().get_module("main").unwrap().ast.clone();
    let mut compilation_unit = parser.get_compilation_unit().clone();

    let mut analyzer = Analyzer::new();
    if let Err(err) = analyzer.start_analysis(&mut compilation_unit) {
        eprintln!("Type Check failed due to:\n{}", err);
        return;
    }

    println!("{:#?}", compilation_unit);
}

fn build_llvm_ir(file: PathBuf) {
    let source = handle_reading_file(&file);
    let tokens = lex(source.as_str());
    //let parent = PathBuf::from(
    //    file.parent()
    //        .expect("Unable to find parent for source file"),
    //);

    let parent = std::env::current_dir().unwrap();


    //
    // Run the configuration and module picker
    //
    let mut package_info = PackageInfo::load(parent.clone(), file.clone()).unwrap();
    //
    //
    //


    let mut parser = Parser::new(tokens, parent);
    let namespace = vec!["main".into()];
    parser
        .parse(PROJECT_ROOT, namespace.clone(), true, &mut package_info)
        .unwrap_or_else(|err| {
            eprintln!("Couldn't parse the program due to: \n{}", err);
            return;
        });

    //let mut ast = parser.get_compilation_unit().get_module("main").unwrap().ast.clone();
    let mut compilation_unit = parser.get_compilation_unit().clone();

    let mut analyzer = Analyzer::new();
    if let Err(err) = analyzer.start_analysis(&mut compilation_unit) {
        eprintln!("Type Check failed due to:\n{}", err);
        return;
    }

    let ctx = CodeGen::create_context();
    let mut codegen_mod = CodeGenModules::new();
    let modules =  codegen_mod.compile(&ctx, compilation_unit.clone(), false)
        .unwrap_or_else(|err| {
            eprintln!("ERROR When compiling:");
            panic!("{:?}", err);
    });

    for (name, module, _) in modules {
        println!(">>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>");
        println!("[+] INFO: {}", name);
        module.print_to_stderr();
        if module.verify().is_err() {
            panic!("Invalid LLVM IR");
        }
        println!(">>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>");
    }
}

fn build_object(file: PathBuf) {
    let source = handle_reading_file(&file);
    let tokens = lex(source.as_str());
    //let parent = PathBuf::from(
    //    file.parent()
    //    .expect("Unable to find parent for source file"),
    //);

    let parent = std::env::current_dir().unwrap();

    //
    // Run the configuration and module picker
    //
    let mut package_info = PackageInfo::load(parent.clone(), file.clone()).unwrap();
    //
    //
    //

    let mut parser = Parser::new(tokens, parent);



    let namespace = vec!["main".into()];
    parser
        .parse(PROJECT_ROOT, namespace.clone(), true, &mut package_info)
        .unwrap_or_else(|err| {
            eprintln!("Couldn't parse the program due to: \n{}", err);
            return;
        });

    //let mut ast = parser.get_compilation_unit().get_module("main").unwrap().ast.clone();
    let mut compilation_unit = parser.get_compilation_unit().clone();

    let mut analyzer = Analyzer::new();
    if let Err(err) = analyzer.start_analysis(&mut compilation_unit) {
        eprintln!("Type Check failed due to:\n{}", err);
        return;
    }

    let file_name = file.to_str().unwrap();
    let module_name = file_name
        .split(".")
        .next()
        .map(|n| n.to_string())
        .unwrap_or(file_name.replace(".alp", ""));


    let ctx = CodeGen::create_context();
    let mut codegen_mod = CodeGenModules::new();
    let modules =  codegen_mod.compile(&ctx, compilation_unit.clone(), false)
        .unwrap_or_else(|err| {
            eprintln!("ERROR When compiling:");
            panic!("{:?}", err);
    });

    for (name, module, namespace) in modules {
        linker::ObjectCompiler::compile_module(&module, &name, file.parent().unwrap(), namespace);
    }
    linker::ObjectLinker::compile_runtime(&module_name);
}

fn print_tokens(file: PathBuf) {
    let source = handle_reading_file(&file);
    let tokens = lex(source.as_str());
    _print_tokens(tokens.clone());
}

fn compile_program(file: PathBuf) {
    // get the start time of compilation process
    let start = Instant::now();

    let source = handle_reading_file(&file);
    let tokens = lex(source.as_str());
    let parent = std::env::current_dir().unwrap();

    //
    // Run the configuration and module picker
    //
    let mut package_info = PackageInfo::load(parent.clone(), file.clone()).unwrap();
    //
    //
    //

    let mut parser = Parser::new(tokens, parent);
    let namespace = vec!["main".into()];
    let parser_err = parser
        .parse(file.file_name().unwrap().to_str().unwrap().into(), namespace.clone(), true, &mut package_info).err();

    if let Some(err) = parser_err {
        for error in parser.get_all_errors() {
            print_error(error);
        }
        print_error(err);
        return 
    }

    //let mut ast = parser.get_compilation_unit().get_module("main").unwrap().ast.clone();
    let mut compilation_unit = parser.get_compilation_unit().clone();

    let mut analyzer = Analyzer::new();
    if let Err(err) = analyzer.start_analysis(&mut compilation_unit) {
        // print the warnings and the error if any
        let warnings = analyzer.get_all_warnings();
        for warning in warnings {
            print_error(warning);
        }
        print_error(err);
        return;
    }

    // todo: abstract this away for good
    // print the warnings
    let warnings = analyzer.get_all_warnings();
    for warning in warnings {
        print_error(warning);
    }

    let module_name = file.file_stem().unwrap().to_str().unwrap().to_string();

    let ctx = CodeGen::create_context();
    let mut codegen_mod = CodeGenModules::new();
    let modules =  codegen_mod.compile(&ctx, compilation_unit.clone(), false)
        .unwrap_or_else(|err| {
            print_error(err);
            std::process::exit(1);
    });

    let mut object_files = Vec::new();
    for (module_name, module_ref, namespace) in modules {
        print_error(CompilationMsg::CompilationStage(module_name.clone()));
        let obj_file = linker::ObjectCompiler::compile_module(&module_ref, &module_name, file.parent().unwrap(), namespace);
        object_files.push(obj_file);
    }
    print_error(CompilationMsg::BuildingStage(module_name.clone()));
    linker::ObjectLinker::link(&module_name, object_files, linker::ObjectLinker::compile_runtime(&module_name)).unwrap();

    let duration = start.elapsed();
    print_error(CompilationMsg::Done(duration));
}

fn _print_tokens(tokens: Vec<Token>) {
    for token in tokens {
        println!("{}: {:?}", token.lexeme, token.token_type);
    }
}
