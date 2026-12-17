//! The host objects the parser asks the host to make (ADR-21905 D6).
//!
//! A unit-level `BEGIN` runs against the unit's pad, so the parser keeps the
//! containers of the unit's variables (ADR-20166 §2.1). It cannot build them
//! itself, having no runtime values: it describes each one and the host makes
//! it. The host installs its factory before it runs a compiling parse; with
//! none installed (a parse that runs nothing), there is no container.

use super::{HostValue, Literal};
use std::sync::OnceLock;

/// A Scalar container to make.
pub(crate) struct ScalarCell<'a> {
    /// The variable's name as a type-check failure shows it (`$x`).
    pub(crate) shown_name: &'a str,
    /// The type the container is constrained to, if any.
    pub(crate) constraint: Option<&'a str>,
    /// What the container starts holding.
    pub(crate) value: Literal,
    /// What `Nil` restores, if not `Any`.
    pub(crate) default: Option<Literal>,
}

/// What the host makes for the parser.
pub(crate) struct HostFactory {
    /// A Scalar container.
    pub(crate) scalar_cell: fn(&ScalarCell<'_>) -> HostValue,
    /// The language object `$?LANG` is where these slang activations are in
    /// force (`parser::stmt::simple::slang_lang`).
    pub(crate) comp_lang: fn(&[crate::slang_link::SlangUseSpec]) -> HostValue,
    /// What an unsupplied optional parameter binds (its type object, or an
    /// empty `@`/`%` container).
    pub(crate) missing_param_value: fn(&super::ParamDef) -> HostValue,
    /// A pair in a `$` container (`$(key => value)`), which list context
    /// does not flatten nor a call read as a named argument.
    pub(crate) itemized_pair: fn(&str, Literal) -> HostValue,
}

static HOST_FACTORY: OnceLock<&'static HostFactory> = OnceLock::new();

/// Install the host's factory. The first install wins; there is one host.
// Cost: O(1).
pub(crate) fn install_host_factory(factory: &'static HostFactory) {
    let _ = HOST_FACTORY.set(factory);
}

/// A Scalar container `cell` describes, as a literal, or `None` with no host.
// Cost: O(1) besides the host's work.
pub(crate) fn scalar_cell(cell: &ScalarCell<'_>) -> Option<Literal> {
    let factory = HOST_FACTORY.get()?;
    Some(Literal::from_host((factory.scalar_cell)(cell)))
}

/// The language object for `activations`, or `None` with no host.
// Cost: O(1) besides the host's work.
pub(crate) fn comp_lang(activations: &[crate::slang_link::SlangUseSpec]) -> Option<HostValue> {
    let factory = HOST_FACTORY.get()?;
    Some((factory.comp_lang)(activations))
}

/// A typed scalar's container in its static state: holding the type object
/// `ty` and constrained to it, as rakudo's `BEGIN` sees it (ADR-20166 §2.1).
/// `Nil` resets it to its type object (rakudo: `.VAR.default` is the type).
// Cost: O(1) besides the host's work.
pub(crate) fn typed_scalar_cell(name: &str, ty: &str) -> Option<Literal> {
    with_typed_scalar(name, ty, scalar_cell)
}

/// Run `make` on the description of a typed scalar's static container (see
/// [`typed_scalar_cell`]).
// Cost: O(n), n = length of `name`, besides `make`.
pub(crate) fn with_typed_scalar<T>(
    name: &str,
    ty: &str,
    make: impl FnOnce(&ScalarCell<'_>) -> T,
) -> T {
    let shown = if name.starts_with('&') {
        name.to_string()
    } else {
        format!("${name}")
    };
    let type_object = Literal::package(crate::symbol::Symbol::intern(ty));
    make(&ScalarCell {
        shown_name: &shown,
        constraint: Some(ty),
        value: type_object.clone(),
        default: Some(type_object),
    })
}

/// What the unsupplied optional parameter `param` binds, or `None` with no
/// host.
// Cost: O(1) besides the host's work.
pub(crate) fn missing_param_value(param: &super::ParamDef) -> Option<HostValue> {
    let factory = HOST_FACTORY.get()?;
    Some((factory.missing_param_value)(param))
}

/// The itemized pair `$(key => value)` as a literal; the bare pair with no
/// host.
// Cost: O(|key|) besides the host's work.
pub(crate) fn itemized_pair(key: &str, value: Literal) -> Literal {
    match HOST_FACTORY.get() {
        Some(factory) => Literal::from_host((factory.itemized_pair)(key, value)),
        None => Literal::pair(key.to_string(), value),
    }
}
