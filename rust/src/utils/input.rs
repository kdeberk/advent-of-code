use std::fs;

use crate::utils::error::InputError;

/// Reads the contents of the given filename and either returns either the contents as an owned string, or an
///  InputError.
pub fn read_content(fname: &str) -> Result<String, InputError> {
    let res = fs::read_to_string(fname);
    match res {
        Ok(contents) => Ok(contents.trim().to_owned()),
        Err(err) => Err(InputError::MissingFile(fname.to_owned(), err)),
    }
}

/// Reads the contents of the given filename and either returns either the contents as a Vector of individual lines,
///  with the final empty line removed, or an InputError.
pub fn read_lines(fname: &str) -> Result<Vec<String>, InputError> {
    let res = fs::read_to_string(fname);
    match res {
        Ok(contents) => Ok(contents.trim().split("\n").map(|s| s.to_owned()).collect()),
        Err(err) => Err(InputError::MissingFile(fname.to_owned(), err)),
    }
}
