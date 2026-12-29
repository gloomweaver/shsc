//! Source text to flat AST. Each pass is a separate module with its own dump.
pub mod ast;
pub mod colour;
pub mod docs;
pub mod dump;
pub mod fmt;
pub mod intern;
pub mod layout;
pub mod lexer;
pub mod parser;
pub mod save;
pub mod span;
