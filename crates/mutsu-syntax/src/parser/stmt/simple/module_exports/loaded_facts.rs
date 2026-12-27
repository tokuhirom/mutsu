//! The importer's parse reads the unit a `use` loaded (ADR-17558 §2.2).
//!
//! A compiling parse loads a `use`d module when it reaches the statement
//! (`crate::compile_time_loader`), so what the module provides is known from
//! the module itself rather than predicted: routines whose names a module
//! computes at run time (`OUR::{'&postfix:<' ~ $code ~ '>'} := ...` in a loop,
//! Moneys, #9500), the precedence an operator declared, and the declarators an
//! `EXPORTHOW` merge at BEGIN time gave the module (CompUnit::Util's
//! `re-exporthow`, #17557). These replace the parse-time probe of ADR-0124 /
//! ADR-17557, which ran such a module in a second interpreter to learn them.
//!
//! The static scan still supplies everything else, and is all an analysis
//! parse (which loads nothing) has.

use super::InlineModuleExport;

/// Register in the current scope what the loaded unit of `module` (its bare
/// name, no dist selectors) provides to a `use` importing `import_tags`
/// (`None`: every tag, the `use`'s arguments go to a `sub EXPORT`) at parse
/// site `site`. Does nothing when no loader is reachable.
// Cost: O(e * n + d), e = exported routines, n = built-in operator count,
// d = declarators.
pub fn register_loaded_unit_facts(module: &str, import_tags: Option<&[String]>, site: u32) {
    let Some(facts) = crate::compile_time_loader::loaded_facts(module, import_tags, site) else {
        return;
    };
    apply_loaded_exports(facts.exports);
    super::installed_names::record_hooked(module, &facts.hook_keys);
    record_loaded_vars(module, &facts.table_vars, &facts.hook_vars);
    // The types the loaded unit made visible (ADR-17558 plan A.3).
    for name in &facts.types {
        super::register_imported_type(name);
    }
    for declarator in &facts.declarators {
        let keyword = declarator.keyword.as_str();
        match declarator.directive.as_str() {
            "DECLARE" => {
                super::register_scoped_declare_keyword(module, keyword, declarator.is_role)
            }
            "SUPERSEDE" => super::register_scoped_supersede_keyword(module, keyword),
            _ => {}
        }
    }
}

/// Add to the scan's record of the variables and constants `module` exports
/// (`exported_vars`) what its loaded unit lists that the scan missed: its
/// export table's entries `table` (export key, tags), a stash export or a
/// constant under a computed name, and the literal keys `hook` of the map
/// its `sub EXPORT` returned for this `use` (ADR-17558 §7.28). A module
/// whose export set the scan could not know (`None`) gets the loaded list
/// when it lists anything.
/// The scan's own entries stay: they know the package a variable is declared
/// in, and the values of an exported enum, which the table does not list.
// Cost: O((t + h) * s), t = table entries, h = hook keys, s = scanned entries.
fn record_loaded_vars(module: &str, table: &[(String, Vec<String>)], hook: &[String]) {
    use super::exported_vars::{self, ExportedVar};
    let mut vars: Vec<ExportedVar> = exported_vars::scanned_exported_vars(module)
        .map(|vars| vars.to_vec())
        .unwrap_or_default();
    let before = vars.len();
    let mut keys: std::collections::HashSet<String> =
        vars.iter().map(ExportedVar::export_key).collect();
    for (key, tags) in table {
        if !keys.insert(key.clone()) {
            continue;
        }
        let (name, term) = match crate::term_names::term_spelling(key) {
            Some(spelled) => (spelled.to_string(), true),
            None => (key.clone(), false),
        };
        vars.push(ExportedVar {
            name,
            package: module.to_string(),
            tags: tags.clone(),
            term,
            hook: false,
        });
    }
    for var in exported_vars::hook_vars(module, hook).iter() {
        if keys.insert(var.export_key()) {
            vars.push(var.clone());
        }
    }
    if vars.len() != before {
        exported_vars::record(module, Some(vars.into()));
    }
}

/// Register in the current scope the routines a loaded unit exports to the
/// `use` being parsed: their names, and the precedence of the operators.
// Cost: O(e * n), e = exported routines, n = built-in operator count.
pub fn apply_loaded_exports(exports: Vec<crate::compile_time_loader::LoadedExport>) {
    // An operator's `Routine.prec` record is what the importer's own
    // operators relate to (`is equiv(&infix:<imported>)`) and what a `multi`
    // candidate of it inherits, as for an operator declared in the unit.
    for export in &exports {
        if let Some(prec) = &export.op_prec {
            super::super::registry::register_op_prec(&export.name, prec.clone());
        }
    }
    let exports: Vec<InlineModuleExport> = exports
        .into_iter()
        .map(|export| {
            let (precedence, associativity) = parser_precedence(export.op_prec.as_ref());
            InlineModuleExport {
                name: export.name,
                precedence,
                associativity,
                is_test_assertion: false,
            }
        })
        .collect();
    super::apply_module_exports(&exports);
}

/// The parser's numeric precedence level and associativity for a loaded
/// operator's `Routine.prec` hash: the level of the built-in operator it was
/// derived from, moved by one step per `is tighter` / `is looser` step.
// Cost: O(n), n = built-in operator count.
pub(in crate::parser::stmt::simple) fn parser_precedence(
    prec: Option<&crate::op_prec::OpPrec>,
) -> (Option<i32>, Option<String>) {
    let Some(prec) = prec else {
        return (None, None);
    };
    let field = |key: &str| {
        prec.entries()
            .find(|(k, _)| *k == key)
            .map(|(_, v)| v.to_string())
    };
    let level = field("prec").and_then(|level| {
        let (base, steps) = crate::op_prec::split_prec_marks(&level);
        crate::op_prec::infix_symbols_with_prec(&base)
            .find_map(super::super::registry::resolve_op_precedence)
            .map(|anchor| anchor + super::super::registry::PREC_STEP * steps)
    });
    let assoc = field("assoc").filter(|assoc| assoc != "left");
    (level, assoc)
}
