//! Turns bytecode into bytes and back, so it can be stored in an executable.

use crate::chunk::{Bytecode, Capture, Constant, Function, RuntimeType, Struct};
use liurnia_frontend::position::LineColumn;
use std::rc::Rc;

impl Bytecode {
    pub fn encode(&self) -> Vec<u8> {
        let mut writer = Writer(Vec::new());
        writer.number(self.global_count);
        writer.list(&self.entries, |writer, entry| writer.number(*entry));
        writer.list(&self.structs, |writer, details| {
            writer.string(&details.name);
            writer.list(&details.fields, |writer, (name, field_type)| {
                writer.string(name);
                writer.number(field_type.encode() as usize);
            });
            writer.list(&details.methods, |writer, name| writer.string(name));
        });
        writer.list(&self.functions, |writer, function| {
            writer.string(&function.name);
            writer.string(&function.file);
            writer.list(&function.parameters, |writer, parameter| {
                writer.number(parameter.encode() as usize)
            });
            writer.number(function.required as usize);
            writer.0.push(u8::from(function.uses_this));
            writer.number(function.slots as usize);
            writer.list(&function.captures, |writer, capture| {
                let (kind, index) = match capture {
                    Capture::Local(slot) => (0, slot),
                    Capture::Outer(index) => (1, index),
                };
                writer.0.push(kind);
                writer.number(*index as usize);
            });
            writer.bytes(&function.code);
            writer.list(&function.constants, |writer, constant| match constant {
                Constant::Number(number) => {
                    writer.0.push(0);
                    writer.0.extend(number.to_le_bytes());
                }
                Constant::String(string) => {
                    writer.0.push(1);
                    writer.string(string);
                }
            });
            writer.list(&function.positions, |writer, (offset, position)| {
                writer.number(*offset as usize);
                writer.number(position.line as usize);
                writer.number(position.column as usize);
            });
        });
        writer.0
    }

    /// None if the bytes are not a complete program.
    pub fn decode(bytes: &[u8]) -> Option<Bytecode> {
        let mut reader = Reader(bytes);
        let bytecode = Bytecode {
            global_count: reader.number()?,
            entries: reader.list(Reader::number)?,
            structs: reader.list(|reader| {
                Some(Struct {
                    name: reader.string()?.to_string(),
                    fields: reader.list(|reader| {
                        Some((Rc::from(reader.string()?), reader.runtime_type()?))
                    })?,
                    methods: reader.list(|reader| reader.string().map(Rc::from))?,
                })
            })?,
            functions: reader.list(|reader| {
                Some(Function {
                    name: reader.string()?.to_string(),
                    file: Rc::from(reader.string()?),
                    parameters: reader.list(Reader::runtime_type)?,
                    required: reader.small()?,
                    uses_this: reader.take(1)?[0] == 1,
                    slots: reader.small()?,
                    captures: reader.list(|reader| match reader.take(1)?[0] {
                        0 => Some(Capture::Local(reader.small()?)),
                        1 => Some(Capture::Outer(reader.small()?)),
                        _ => None,
                    })?,
                    code: reader.bytes()?.to_vec(),
                    constants: reader.list(|reader| match reader.take(1)?[0] {
                        0 => {
                            let bytes = reader.take(8)?.try_into().ok()?;
                            Some(Constant::Number(f64::from_le_bytes(bytes)))
                        }
                        1 => Some(Constant::String(Rc::from(reader.string()?))),
                        _ => None,
                    })?,
                    positions: reader.list(|reader| {
                        let offset = reader.number()? as u32;
                        let line = reader.number()? as u32;
                        let column = reader.number()? as u32;
                        Some((offset, LineColumn { line, column }))
                    })?,
                })
            })?,
        };
        reader.0.is_empty().then_some(bytecode)
    }
}

struct Writer(Vec<u8>);

impl Writer {
    fn number(&mut self, number: usize) {
        self.0.extend((number as u64).to_le_bytes());
    }

    fn bytes(&mut self, bytes: &[u8]) {
        self.number(bytes.len());
        self.0.extend(bytes);
    }

    fn string(&mut self, string: &str) {
        self.bytes(string.as_bytes());
    }

    fn list<T>(&mut self, items: &[T], write: impl Fn(&mut Self, &T)) {
        self.number(items.len());
        for item in items {
            write(self, item);
        }
    }
}

struct Reader<'a>(&'a [u8]);

impl<'a> Reader<'a> {
    fn take(&mut self, count: usize) -> Option<&'a [u8]> {
        if count > self.0.len() {
            return None;
        }
        let (taken, rest) = self.0.split_at(count);
        self.0 = rest;
        Some(taken)
    }

    fn number(&mut self) -> Option<usize> {
        let bytes = self.take(8)?.try_into().ok()?;
        usize::try_from(u64::from_le_bytes(bytes)).ok()
    }

    fn small(&mut self) -> Option<u16> {
        u16::try_from(self.number()?).ok()
    }

    fn runtime_type(&mut self) -> Option<RuntimeType> {
        self.small().map(RuntimeType::decode)
    }

    fn bytes(&mut self) -> Option<&'a [u8]> {
        let count = self.number()?;
        self.take(count)
    }

    fn string(&mut self) -> Option<&'a str> {
        std::str::from_utf8(self.bytes()?).ok()
    }

    fn list<T>(&mut self, read: impl Fn(&mut Self) -> Option<T>) -> Option<Vec<T>> {
        let count = self.number()?;
        (0..count).map(|_| read(self)).collect()
    }
}
