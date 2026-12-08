//! Hub module re-exporting the static-analysis submodules
//! and their key result types

pub mod annotations;
pub mod component;
pub mod domain;
pub mod element;
pub mod location;
pub mod package;
pub mod symbols;
pub mod drivers;
pub mod dependency;
pub mod elaboration;
pub mod platform;
pub mod ports;
pub mod structs;
pub mod memory_image;

pub use location::Location; // TODO remove these pub uses
pub use package::PackageAnalysis;
pub use ports::Port;
pub use structs::StructField;
