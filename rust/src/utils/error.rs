use std::{fmt, io};

#[derive(Debug)]
pub enum InputError {
    MissingFile(String, io::Error),
    InvalidContents(String),
}

impl fmt::Display for InputError {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            InputError::MissingFile(fname, err) => {
                write!(f, "could not read the input file {fname}: {err}")
            }
            InputError::InvalidContents(str) => {
                write!(f, "could not parse the contents of the file: {str}")
            }
        }
    }
}
