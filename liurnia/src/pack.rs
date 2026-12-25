//! Standalone executables: a copy of this program with bytecode added at the end,
//! then the length of the bytecode, then a mark.

use liurnia_backend::Bytecode;
use std::fs::{self, File};
use std::io::{self, Read, Seek, SeekFrom, Write};
use std::path::Path;

const MARK: &[u8; 8] = b"LIURNIA1";
const END: u64 = 16;

/// The program stored in this executable, if there is one.
pub fn stored_program() -> io::Result<Option<Bytecode>> {
    let Some(bytes) = stored_bytes(&std::env::current_exe()?)? else {
        return Ok(None);
    };
    match Bytecode::decode(&bytes) {
        Some(bytecode) => Ok(Some(bytecode)),
        None => Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "The program in this executable is damaged",
        )),
    }
}

/// Write an executable that runs `bytecode`.
pub fn write_executable(bytecode: &Bytecode, path: &Path) -> io::Result<()> {
    // The name has no extension, so make sure it is not some unrelated file.
    if path.exists() && !(path.is_file() && stored_bytes(path)?.is_some()) {
        return Err(io::Error::new(
            io::ErrorKind::AlreadyExists,
            "it exists and is not a Liurnia executable",
        ));
    }
    // Replace the file in one step. macOS can stop a program that was changed in place.
    let mut unfinished = path.as_os_str().to_owned();
    unfinished.push(format!(".{}.tmp", std::process::id()));
    let unfinished = Path::new(&unfinished);
    let result = write_unfinished(bytecode, unfinished).and_then(|()| fs::rename(unfinished, path));
    if result.is_err() {
        let _ = fs::remove_file(unfinished);
    }
    result
}

fn write_unfinished(bytecode: &Bytecode, path: &Path) -> io::Result<()> {
    // Copying also keeps the permission to run it.
    fs::copy(std::env::current_exe()?, path)?;
    let mut file = File::options().append(true).open(path)?;
    let bytes = bytecode.encode();
    file.write_all(&bytes)?;
    file.write_all(&(bytes.len() as u64).to_le_bytes())?;
    file.write_all(MARK)
}

fn stored_bytes(path: &Path) -> io::Result<Option<Vec<u8>>> {
    let mut file = File::open(path)?;
    let size = file.metadata()?.len();
    if size < END {
        return Ok(None);
    }
    file.seek(SeekFrom::Start(size - END))?;
    let mut length = [0; 8];
    let mut mark = [0; 8];
    file.read_exact(&mut length)?;
    file.read_exact(&mut mark)?;
    let length = u64::from_le_bytes(length);
    if &mark != MARK || length > size - END {
        return Ok(None);
    }
    file.seek(SeekFrom::Start(size - END - length))?;
    let mut bytes = vec![0; length as usize];
    file.read_exact(&mut bytes)?;
    Ok(Some(bytes))
}
