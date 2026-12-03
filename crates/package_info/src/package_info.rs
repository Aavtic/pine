use utils::{get_all_files_and_directories_in_dir, get_all_directories_in_dir};
use config::constants;

use std::path::{PathBuf, Path};
use toml::Table;
use toml::map::Map;
use toml::value::Value;

use std::collections::HashMap;

#[derive(Debug, Clone)]
pub enum PackageInfoState {
    NotLoaded,
    Info(PackageInfo),
}

#[derive(Debug, Clone)]
pub struct Module {
    pub module_path: PathBuf,
    // the source files within the module
    pub module_source_files: Vec<PathBuf>,
    // Each module can have module inside them too
    pub modules: Vec<Module>,
}

#[derive(Debug, Clone)]
pub struct PackageInfo {
    pub package_name: String,
    pub modules: Vec<Module>,
    pub package_path: PathBuf,
    pub module_memory: HashMap<String, Module>,
    pub main_module_source_files: Vec<PathBuf>,
}

impl PackageInfo {
    // recursively loads all the packges from the project root
    pub fn load(path: PathBuf,  main_path: PathBuf) -> Result<Self, String> {
        // get all the files in the path
        let files = get_all_files_and_directories_in_dir(path.to_str().unwrap()).iter().map(|file| PathBuf::from(file)).collect::<Vec<PathBuf>>();

        // Check if pine.toml is present in the path
        if !files.iter().any(|file_path| file_path.file_name().unwrap().to_str().unwrap() == constants::PINE_CONFIGURATION_FILE) {
            return Err(format!("{} not found in {}", constants::PINE_CONFIGURATION_FILE, path.to_str().unwrap()));
        }

        let configuration_file = files.iter().find(|x| x.file_name().unwrap().to_str().unwrap() == constants::PINE_CONFIGURATION_FILE).unwrap();

        // Get the package info
        Ok(Self::load_pine_configurations_and_modules(configuration_file, main_path).unwrap())
    }

    fn load_pine_module(path: PathBuf) -> Module {
        // get all the files in the path
        let files = get_all_directories_in_dir(path.to_str().unwrap()).iter().map(|x| PathBuf::from(x)).collect::<Vec<_>>();

        // get all the modules in current dir 
        let mut module_dirs: Vec<PathBuf> = Vec::new();
        for file in files {
            if file.is_dir() {
                module_dirs.push(file)
            }
        }


        return Module {
            module_path: path.clone(),
            module_source_files: utils::get_all_source_files_in_dir(path),
            modules: module_dirs.iter().map(|module_dir| Self::load_pine_module(module_dir.clone())).collect(),
        }
    }

    fn confirm_is_module(dir: &PathBuf) -> bool {
        // make this better
        for file in utils::get_all_files_in_dir(dir.to_str().unwrap()) {
            if PathBuf::from(file).file_name().unwrap().to_str().unwrap().contains(&format!("{}", constants::PINE_EXTENSION)) {
                return true;
            }
        }

        return false;
    }

    fn load_pine_configurations_and_modules(path: &PathBuf, main_path: PathBuf) -> Result<Self, String> {
        let configurations = Self::load_toml(path);

        if configurations["name"].as_str().is_none() {
            return Err(format!("Could not find name declaration in {}", path.to_str().unwrap()));
        }

        //
        // We need to get the source files in the same namespace as the main source file to land
        // them in same namespace
        let main_dir = {
            if main_path.parent().unwrap().to_path_buf().is_empty() {
                std::env::current_dir().unwrap()
            } else if main_path.parent().unwrap() == PathBuf::from(".") {
                std::env::current_dir().unwrap()
            }else {
                main_path.parent().unwrap().to_path_buf()
            }
        };

        let source_files_without_main = utils::get_all_source_files_in_dir(main_dir).into_iter()
            .filter(|file| file.file_name().unwrap() != main_path.file_name().unwrap())
            .collect::<Vec<_>>();
        //
        //

        let module_folder = path.parent().unwrap();

        let pine_modules = Self::load_pine_module(module_folder.to_path_buf());

        Ok(Self {
            package_name: configurations["name"].as_str().unwrap().to_string(),
            package_path: PathBuf::from(path),
            modules: pine_modules.modules,
            module_memory: HashMap::new(),
            main_module_source_files: source_files_without_main.iter().cloned().collect(),
        })
    }

    fn load_toml(file: &PathBuf) -> Map<String, Value> {
        // read the file
        let contents = utils::read_from_file(file).unwrap();

        // parse the toml
        return contents.parse::<Table>().unwrap();
    }
}


impl PackageInfo {
    pub fn get_module(&mut self, namespace: Vec<String>) -> Option<Module> {
        //let mut namespace = namespace.clone();
        //let mut namespace_chain = namespace.iter_mut();
        let namespace_root = namespace.first().unwrap().clone();

        // Check if the namespace root is the package name or not
        if !namespace_root.eq(&self.package_name) {
            return None;
        }

        // walk through the modules matching each on by name
        // if not found, return None

        // TODO: Create a NULL module for this;

        let mut res_module = None;
        let mut modules: Vec<Module> = self.modules.clone();
        let key = namespace.join("_");

        // return the module if it is searched before
        if self.module_memory.get(&key).is_some() {
            return Some(self.module_memory.get(&key).unwrap().clone());
        }

        for name in namespace.iter().skip(1) {
            let mut found = false;
            for module in modules {
                if module.module_path.file_name().unwrap().to_str().unwrap() == name {
                    res_module = Some(module.clone());
                    found = true;
                    break;
                }
            }
            if !found { 
                return None 
            }
            modules = res_module.clone().unwrap().modules;
        }

        // save the module in memory so future search for this module
        // will be faster
        self.module_memory.insert(key, res_module.clone().unwrap().clone());

        return res_module;
    }

    pub fn get_source_namespace_files(&self) -> Vec<PathBuf> {
        return self.main_module_source_files.clone();
    }
}
