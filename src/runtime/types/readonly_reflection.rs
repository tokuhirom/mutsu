use crate::ast::ReadonlyKind;
use crate::value::{Value, ValueView};
use crate::runtime::Interpreter;

impl Interpreter {
    /// Whether a scalar name is bound directly to a value rather than a Scalar.
    /// An immutable binding reports the value from `.VAR`, while a readonly
    /// alias parameter still reports its Scalar container. The binding cell's
    /// decision is authoritative over a same-named registry entry.
    ///
    /// Aggregate sigils return false: their containers are handled separately
    /// by callers deciding whether a name denotes a Scalar.
    // Cost: O(n + c), n = name length, c = the bounded binding-cell chain.
    pub(crate) fn scalar_name_has_no_container(&self, name: &str) -> bool {
        if name.starts_with(['@', '%', '&']) {
            return false;
        }
        let bare = name.trim_start_matches('$');
        if let Some(is_value) = self.free_term_is_value(bare) {
            return is_value;
        }
        let own_kind = if crate::value::readonly_binding_cells_possible()
            || crate::value::readonly_cells_possible()
        {
            self.env()
                .get(bare)
                .and_then(Self::binding_chain_readonly_kind)
        } else {
            None
        };
        let kind = own_kind.unwrap_or_else(|| self.lexicals.readonly_kind(bare));
        matches!(
            kind,
            Some(
                ReadonlyKind::Immutable
                    | ReadonlyKind::ImmutableValue
                    | ReadonlyKind::ImmutableDeep
                    | ReadonlyKind::TypeObject
            )
        )
    }
}

/// `sources` without the sigilless terms whose argument in `args` is a cell
/// that says it holds a value (`my \s = 5; sub f { g(s) }`): the term is one
/// of a scope around the caller, and its name may be another term's where the
/// arguments are bound.
// Cost: O(a), a = arguments; the names are copied only when one is dropped.
pub(super) fn sources_naming_containers(
    sources: std::sync::Arc<crate::opcode::ArgSourceNames>,
    args: &[Value],
) -> std::sync::Arc<crate::opcode::ArgSourceNames> {
    let outranked = |(name, arg): (&Option<String>, &Value)| {
        name.as_deref()
            .is_some_and(|name| crate::runtime::term_names::term_spelling(name).is_some())
            && matches!(arg.view(), ValueView::ContainerRef(cell) if cell.is_readonly())
    };
    if !sources.iter().zip(args).any(outranked) {
        return sources;
    }
    let names = sources
        .iter()
        .zip(args)
        .map(|pair| (!outranked(pair)).then(|| pair.0.clone()).flatten())
        .collect();
    std::sync::Arc::new(crate::opcode::ArgSourceNames::with_natives(
        names,
        sources.natives().to_vec(),
    ))
}
