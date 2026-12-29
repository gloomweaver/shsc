//! Packages: fetching, storing and choosing them. See `docs/packages.md`.
pub mod cbuild;
pub mod clib;
pub mod ctools;
pub mod cabal;
pub mod json;
pub mod version;
pub mod fetch;
pub mod index;
pub mod store;
pub mod solve;
pub mod github;
pub mod project;
pub mod hpack;
pub mod import;
mod lock;
mod manifest;
pub mod old;
pub mod yaml;
