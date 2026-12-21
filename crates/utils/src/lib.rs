use std::fs;
use std::env;
use std::fs::OpenOptions;
use std::path::PathBuf;
use std::io;
use std::io::Write;
use config::constants;


pub fn read_from_file(file_name: &PathBuf) -> Result<String, std::io::Error> {
    fs::read_to_string(file_name)
}
pub fn get_file_ptr(file_name: PathBuf) -> io::Result<fs::File> {
    fs::File::create(file_name.clone()).unwrap();
    OpenOptions::new()
        .write(true)
        .append(true)
        .create(true) 
        .open(file_name)
}

pub fn append_to_file(file_ptr: &mut fs::File, data: &str) -> Result<(), std::io::Error> {
    writeln!(file_ptr, "{}", data)
}

// TODO: make sure this returns error when path is not found
pub fn get_all_files_in_dir(dir_path: &str) -> Vec<String> {
    let mut result = Vec::new();
    // read_dir returns an iterator, which can be looped through
    for entry in fs::read_dir(dir_path).unwrap() {
        let entry = entry.unwrap();
        let path = entry.path();
        
        // Optional: filter to only show files, not directories or other types
        if path.is_file() {
            result.push(path.to_str().unwrap().to_string());
        }
    }

    return result;
}


// TODO: make sure this returns error when path is not found
pub fn get_all_source_files_in_dir(dir_path: PathBuf) -> Vec<PathBuf> {
    let mut result = Vec::new();
    // read_dir returns an iterator, which can be looped through
    for entry in fs::read_dir(dir_path).unwrap() {
        let entry = entry.unwrap();
        let path = entry.path();
        
        // Optional: filter to only show files, not directories or other types
        if path.is_file() && path.extension().is_some() && path.extension().unwrap().eq(constants::PINE_EXTENSION_WITHOUT_DOT) {
            result.push(path);
        }
    }

    return result;
}

pub fn get_all_files_and_directories_in_dir(dir_path: &str) -> Vec<String> {
    let mut result = Vec::new();
    // read_dir returns an iterator, which can be looped through
    for entry in fs::read_dir(dir_path).unwrap() {
        let entry = entry.unwrap();
        let path = entry.path();
        
        // Optional: filter to only show files, not directories or other types
        result.push(path.to_str().unwrap().to_string());
    }

    return result;
}

pub fn get_all_directories_in_dir(dir_path: &str) -> Vec<String> {
    let mut result = Vec::new();
    // read_dir returns an iterator, which can be looped through
    for entry in fs::read_dir(dir_path).unwrap() {
        let entry = entry.unwrap();
        let path = entry.path();
        
        if path.is_dir() {
            result.push(path.to_str().unwrap().to_string());
        }

    }

    return result;
}

pub fn get_all_files_in_dir_as_path(dir_path: &str) -> Vec<PathBuf> {
    let mut result = Vec::new();
    // read_dir returns an iterator, which can be looped through
    for entry in fs::read_dir(dir_path).unwrap() {
        let entry = entry.unwrap();
        let path = entry.path();
        
        // Optional: filter to only show files, not directories or other types
        if path.is_file() {
            result.push(path);
        }
    }

    return result;
}

pub fn handle_reading_file(source: &PathBuf) -> String {
    match read_from_file(source) {
        Ok(contents) => return contents,
        Err(e) => {
            panic!("ERROR: Could not open file: {} due to: {}", source.to_str().unwrap(), e);
        }
    }
}


// return incoming pathbuf if conversion to relative pathbuf fails
pub fn get_file_relative_path(file: PathBuf) -> PathBuf {
    let Ok(current_dir) = env::current_dir() else {
        return file;
    };

    file.strip_prefix(current_dir)
        .map(PathBuf::from)
        .unwrap_or(file)
}
