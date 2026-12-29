//! Packages: fetching, storing and choosing them. See `docs/packages.md`.
pub mod cbuild;
pub mod clib;
pub mod cabal;
pub mod json;
pub mod version;
pub mod fetch;
pub mod index;
pub mod store;
pub mod solve;
pub mod github;
pub mod project;
mod lock;
mod manifest;
pub mod old;
pub mod yaml;
