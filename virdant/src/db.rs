//! Implements the incremental query database: `Db`.
//! This is doen with the `queries!` macro.
//! Also declares the full set of memoized queries and dispatching each to its builder function.

#[macro_use]
mod macros;
mod graphviz;
mod guts;
mod json;

use std::fmt::Write;
use std::sync::Arc;
use std::sync::Mutex;

use indexmap::IndexSet;
use indexmap::IndexMap;

use crate::analysis::dependency::DependencyGraph;
use crate::analysis::drivers::DriverAnalysis;
use crate::analysis::elaboration::Elaboration;
use crate::analysis::location::Location;
use crate::analysis::package::PackageAnalysis;
use crate::analysis::element::ElementAnalysis;
use crate::analysis::symbols::{SymbolId, SymbolTable};
use crate::analysis::ports::Port;
use crate::analysis::structs::StructField;
use crate::types::typedef::TypeDef;
use crate::types::typedef::TypeIndex;
use crate::types::signature::Signature;
use crate::types::{ExprRoot, Type, Typing, TypingContext};
use crate::diagnostics::Diagnostic;
use crate::package::{PackageId, PackageTable};
use crate::common::source::{Region, Source};
use crate::syntax::parsing::Parsing;

pub use guts::*;

queries! {
    Packages() -> Arc<PackageTable>;
    Source(package: PackageId) -> Source;
    Parsing(package: PackageId) -> Arc<Parsing>;
    SyntaxErrors() -> Arc<Vec<Diagnostic>>; // TODO is this even useful?
    LocationRegion(location: Location) -> Region;
    PackageAnalysis(package: PackageId) -> Arc<PackageAnalysis>;
    ElementAnalysis(symbol_id: SymbolId) -> Arc<ElementAnalysis>;
    SymbolTable() -> Arc<SymbolTable>;
    SymbolLocation(symbol_id: SymbolId) -> Location;
    DriverAnalysis(symbol_id: SymbolId) -> Arc<DriverAnalysis>;
    CheckDrivers(symbol_id: SymbolId) -> Arc<Vec<Diagnostic>>;
    CheckInitial(symbol_id: SymbolId) -> Arc<Vec<Diagnostic>>;
    DependencyGraph(symbol_id: SymbolId) -> Arc<DependencyGraph>;
    DependsonAnalysis(symbol_id: SymbolId) -> Arc<crate::queries::dependson::DependsonAnalysis>;
    CombinationalCycleCheck() -> Arc<Vec<Diagnostic>>;
    MatchCoverage(symbol_id: SymbolId) -> Arc<Vec<Diagnostic>>;
    MissingMatchCases(location: Location) -> Arc<Vec<crate::types::match_coverage::MissingCase>>;
    ClockCheck(symbol_id: SymbolId) -> Arc<crate::clocks::Clocking>;
    TypeDefs() -> Arc<Vec<TypeDef>>;
    TypeDef(symbol_id: SymbolId) -> Arc<TypeDef>;
    TypeAt(location: Location) -> Option<Type>;
    ExprRoots(symbol_id: SymbolId) -> Arc<Vec<ExprRoot>>;
    ExpectedType(exprroot: ExprRoot) -> Option<Type>;
    ExprRootFor(location: Location) -> ExprRoot;
    CtorSignature(ctor_symbol_id: SymbolId) -> Arc<Signature>;
    TypingContext(symbol_id: SymbolId) -> TypingContext;
    Typing(exprroot: ExprRoot) -> Arc<Typing>;
    TypeCheck(symbol_id: SymbolId) -> Arc<Vec<Diagnostic>>;
    Typeof(location: Location) -> Result<Type, Vec<Diagnostic>>;
    Check() -> Arc<Vec<Diagnostic>>;
    CheckPackage(package: PackageId) -> Arc<Vec<Diagnostic>>;
    CrossPackageChecks() -> Arc<Vec<Diagnostic>>;
    DiagnosticsFor(package: PackageId) -> Arc<Vec<Diagnostic>>;
    TypeIndex() -> Arc<TypeIndex>;
    Elaboration(top: SymbolId) -> Arc<Elaboration>;
    PortsOf(symbol_id: SymbolId) -> Arc<Vec<Port>>;
    PlatformFor(symbol_id: SymbolId) -> Result<Option<SymbolId>, Diagnostic>;
    RequiredPorts(symbol_id: SymbolId) -> Arc<crate::analysis::platform::PortRequirement>;
    StructFields(symbol_id: SymbolId) -> Vec<StructField>;
    SymbolReferences(symbol_id: SymbolId) -> Arc<Vec<crate::queries::symbol_references::SymbolReferenceEntry>>;
}

impl Query {
    fn is_input(&self) -> bool {
        matches!(self, Query::Packages() | Query::Source(_))
    }

    fn build(&self, db: &Db) -> CachedVal {
        if self.is_input() {
            panic!("Can't build input");
        }

        let _self = self;

        // when invoked with a Query, dispatch to the given function with the arguments:
        // $buildfn(&mut builder, arg1, ..., argN)
        dispatch_build!(_self, db;
            crate::queries::build_parsing : Parsing(package);
            crate::queries::build_syntax_errors : SyntaxErrors();
            crate::queries::build_package_analysis : PackageAnalysis(analysis);
            crate::analysis::element::build_element_analysis : ElementAnalysis(symbol_id);
            crate::analysis::symbols::build_symboltable : SymbolTable();
            crate::analysis::symbols::build_symbol_location : SymbolLocation(symbol_id);
            crate::analysis::drivers::build_driver_analysis : DriverAnalysis(symbol_id);
            crate::analysis::dependency::build_dependency_graph : DependencyGraph(symbol_id);
            crate::queries::dependson::build_dependson_analysis : DependsonAnalysis(symbol_id);
            crate::queries::combinational_cycles::build_combinational_cycle_check : CombinationalCycleCheck();
            crate::queries::check_drivers : CheckDrivers(symbol_id);
            crate::queries::check_initial : CheckInitial(symbol_id);
            crate::queries::build_match_coverage : MatchCoverage(symbol_id);
            crate::queries::build_missing_match_cases : MissingMatchCases(location);
            crate::queries::clockcheck::clockcheck : ClockCheck(symbol_id);
            crate::queries::find_exprroots : ExprRoots(symbol_id);
            crate::queries::build_expected_type : ExpectedType(location);
            crate::types::typing::build_type_at : TypeAt(location);
            crate::types::typedef::build_typedefs : TypeDefs();
            crate::types::typedef::build_typedef : TypeDef(symbol_id);
            crate::queries::build_typing_context : TypingContext(symbol_id);
            crate::types::typing::build_typing : Typing(expr_root);
            crate::types::typing::typecheck : TypeCheck(symbol_id);
            crate::queries::typecheck::build_exprroot_for : ExprRootFor(location);
            crate::queries::build_typeof : Typeof(location);
            crate::types::typedef::build_type_index : TypeIndex();
            crate::queries::build_location_region : LocationRegion(location);
            crate::queries::check : Check();
            crate::queries::check::check_package : CheckPackage(package);
            crate::queries::check::cross_package_checks : CrossPackageChecks();
            crate::queries::check::diagnostics_for : DiagnosticsFor(package);
            crate::types::signature::build_ctor_signature : CtorSignature(ctor_symbol_id);
            crate::analysis::elaboration::build_elaboration : Elaboration(top);
            crate::analysis::ports::build_ports_of : PortsOf(symbol_id);
            crate::analysis::platform::build_platform_for : PlatformFor(symbol_id);
            crate::analysis::platform::build_required_ports : RequiredPorts(symbol_id);
            crate::analysis::structs::build_struct_fields : StructFields(symbol_id);
            crate::queries::build_symbol_references : SymbolReferences(symbol_id);
        )
    }
}

// These methods are all defined on BOTH Db and on Builder.
// And service the given queries.
db_getter!(get_packages : Packages() -> Arc<PackageTable>);
db_getter!(get_source : Source(package : PackageId) -> Source);
db_getter!(get_parsing : Parsing(package: PackageId) -> Arc<Parsing>);
db_getter!(get_syntax_errors : SyntaxErrors() -> Arc<Vec<Diagnostic>>);
db_getter!(get_package_analysis : PackageAnalysis(package: PackageId) -> Arc<PackageAnalysis>);
db_getter!(get_element_analysis : ElementAnalysis(moddef: SymbolId) -> Arc<ElementAnalysis>);
db_getter!(get_symboltable : SymbolTable() -> Arc<SymbolTable>);
db_getter!(get_symbol_location : SymbolLocation(symbol_id: SymbolId) -> Location);
db_getter!(get_driver_analysis : DriverAnalysis(symbol_id: SymbolId) -> Arc<DriverAnalysis>);
db_getter!(get_dependency_graph : DependencyGraph(symbol_id: SymbolId) -> Arc<DependencyGraph>);
db_getter!(get_dependson_analysis : DependsonAnalysis(symbol_id: SymbolId) -> Arc<crate::queries::dependson::DependsonAnalysis>);
db_getter!(get_combinational_cycle_check : CombinationalCycleCheck() -> Arc<Vec<Diagnostic>>);
db_getter!(check_drivers : CheckDrivers(symbol_id: SymbolId) -> Arc<Vec<Diagnostic>>);
db_getter!(check_initial : CheckInitial(symbol_id: SymbolId) -> Arc<Vec<Diagnostic>>);
db_getter!(get_match_coverage : MatchCoverage(symbol_id: SymbolId) -> Arc<Vec<Diagnostic>>);
db_getter!(get_missing_match_cases : MissingMatchCases(location: Location) -> Arc<Vec<crate::types::match_coverage::MissingCase>>);
db_getter!(get_clockcheck : ClockCheck(symbol_id: SymbolId) -> Arc<crate::clocks::Clocking>);
db_getter!(get_typing_context : TypingContext(item: SymbolId) -> TypingContext);
db_getter!(get_typedefs : TypeDefs() -> Arc<Vec<TypeDef>>);
db_getter!(get_typedef : TypeDef(symbol_id: SymbolId) -> Arc<TypeDef>);
db_getter!(get_exprroots : ExprRoots(symbol_id: SymbolId) -> Arc<Vec<ExprRoot>>);
db_getter!(get_type_at : TypeAt(location: Location) -> Option<Type>);
db_getter!(get_expected_type : ExpectedType(exprroot: ExprRoot) -> Option<Type>);
db_getter!(get_exprroot_for : ExprRootFor(location: Location) -> ExprRoot);
db_getter!(get_typing : Typing(expr_root: ExprRoot) -> Arc<Typing>);
db_getter!(typecheck : TypeCheck(symbol_id: SymbolId) -> Arc<Vec<Diagnostic>>);
db_getter!(get_typeof : Typeof(location: Location) -> Result<Type, Vec<Diagnostic>>);
db_getter!(get_type_index : TypeIndex() -> Arc<TypeIndex>);
db_getter!(get_location_region : LocationRegion(location: Location) -> Region);
db_getter!(check : Check() -> Arc<Vec<Diagnostic>>);
db_getter!(get_check_package : CheckPackage(package: PackageId) -> Arc<Vec<Diagnostic>>);
db_getter!(get_cross_package_checks : CrossPackageChecks() -> Arc<Vec<Diagnostic>>);
db_getter!(diagnostics_for : DiagnosticsFor(package: PackageId) -> Arc<Vec<Diagnostic>>);
db_getter!(get_ctor_signature : CtorSignature(ctor_symbol_id: SymbolId) -> Arc<Signature>);
db_getter!(get_elaboration : Elaboration(top: SymbolId) -> Arc<Elaboration>);
db_getter!(get_ports_of : PortsOf(symbol_id: SymbolId) -> Arc<Vec<Port>>);
db_getter!(get_platform_for : PlatformFor(symbol_id: SymbolId) -> Result<Option<SymbolId>, Diagnostic>);
db_getter!(get_required_ports : RequiredPorts(symbol_id: SymbolId) -> Arc<crate::analysis::platform::PortRequirement>);
db_getter!(get_struct_fields : StructFields(symbol_id: SymbolId) -> Vec<StructField>);
db_getter!(get_symbol_references : SymbolReferences(symbol_id: SymbolId) -> Arc<Vec<crate::queries::symbol_references::SymbolReferenceEntry>>);
