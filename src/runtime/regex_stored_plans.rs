//! Precompiled rule plans (ADR-17640 §2.2): stored with the module that
//! declares the rules, and reused wherever their recorded inputs still hold.
//!
//! **Writing.** When a module loads without a plans file for its current
//! source, the load notes the token table as it stood before the module ran
//! ([`RulePlanSession`]). After the mainline has run, every rule the load
//! added is parsed under the package that declares it, as a first match
//! would parse it, and each static plan whose parse was cacheable is stored
//! with its `PlanInputs` (`precomp::plan_file`). One plan per declaration,
//! not one per grammar that inherits it (§6, Q3). A body that fails to parse
//! is skipped and keeps failing where it does today, at its first match. The
//! pass parses only static patterns, so it runs no user code.
//!
//! **Reading.** A load that finds an intact plans file installs its entries in
//! a per-thread table keyed by pattern text, still encoded. A parse-memo miss
//! for a static pattern asks the table before parsing: an entry is used when
//! every recorded question, asked again under the package the pattern is
//! being parsed in (the dispatch package for an inherited rule), gets the
//! recorded answer. Otherwise the pattern is parsed as before. The table sits
//! behind `REGEX_PARSE_CACHE`, so a served plan is memoized there like a
//! parsed one and nothing above the memo changes.
//!
//! `MUTSU_PRECOMP_VERIFY=1` parses anyway when a stored plan is served and
//! requires the fresh plan to encode to the same bytes, exiting 70 otherwise.

use super::Interpreter;
use super::regex_parser::RegexParser;
use crate::regex_syntax::plan_inputs::PlanInputs;
use crate::runtime::RegexPattern;
use std::cell::RefCell;
use std::rc::Rc;
use std::sync::Arc;

/// One stored plan: the pattern text it was parsed from, the questions the
/// parse asked, and the plan's encoding (`regex_plan_codec`).
#[derive(serde::Serialize, serde::Deserialize)]
struct StoredPlan {
    text: String,
    inputs: PlanInputs,
    plan: Vec<u8>,
}

/// An installed stored plan, decoded only when a parse asks for its text.
struct StoredEntry {
    inputs: Arc<PlanInputs>,
    plan: Vec<u8>,
}

thread_local! {
    static STORED: RefCell<rustc_hash::FxHashMap<Box<str>, Vec<Rc<StoredEntry>>>> =
        RefCell::new(rustc_hash::FxHashMap::default());
}

/// What a module load that writes plans remembers until its mainline has run.
pub(crate) struct RulePlanSession {
    source_path: std::path::PathBuf,
    source_hash: u64,
    before: Arc<crate::runtime::registry::TokenDefsMap>,
}

impl Interpreter {

    /// After a module's mainline ran without an error: parse and store the
    /// plans of the rules it declared (see the module docs).
    // Cost: O(r * p), r = rules the load added, p = one rule body's parse.
    pub(crate) fn finish_rule_plans(&mut self, session: RulePlanSession) {
        let added = {
            let routines = self.types.routines();
            let mut added = Vec::new();
            for (key, defs) in routines.token_defs.iter() {
                let old = session.before.get(key);
                for def in defs {
                    if !old.is_some_and(|old| old.iter().any(|d| Arc::ptr_eq(d, def))) {
                        added.push((def.package, def.name));
                    }
                }
            }
            added
        };
        let mut seen = std::collections::HashSet::new();
        let mut plans = Vec::new();
        let saved_err = crate::runtime::regex_parse::PENDING_REGEX_ERROR
            .with(|e| e.borrow_mut().take());
        for (package, name) in added {
            for (text, pkg, owner, _sym) in
                self.resolve_token_patterns_static_in_pkg(name.as_str(), package)
            {
                if pkg != package
                    || !crate::runtime::regex_parse::regex_pattern_is_static(&text)
                    || !seen.insert(text.clone())
                {
                    continue;
                }
                let parsed = self.parse_candidate_in_pkg(&text, pkg, owner);
                crate::runtime::regex_parse::PENDING_REGEX_ERROR.with(|e| e.borrow_mut().take());
                let Some(parsed) = parsed else { continue };
                let Some(inputs) = parsed.derived.plan_inputs.get() else {
                    continue;
                };
                if inputs.uncacheable {
                    continue;
                }
                if let Some(plan) = super::regex_plan_codec::encode_plan(&parsed) {
                    plans.push(StoredPlan {
                        text,
                        inputs: (**inputs).clone(),
                        plan,
                    });
                }
            }
        }
        crate::runtime::regex_parse::PENDING_REGEX_ERROR.with(|e| *e.borrow_mut() = saved_err);
        if let Ok(body) = bincode::serde::encode_to_vec(&plans, bincode::config::standard()) {
            crate::precomp::plan_file::save_plans(&session.source_path, session.source_hash, &body);
        }
    }

    /// A stored plan for static `pattern` whose recorded answers all hold in
    /// the current package, decoded; `None` to parse as before.
    // Cost: O(1) when no stored plan has this text; otherwise O(e * q) to
    // find one (e = entries for the text, q = their recorded questions) plus
    // O(n) to decode it, n = its size.
    pub(super) fn stored_rule_plan(&self, pattern: &str) -> Option<RegexPattern> {
        let entries = STORED.with(|s| s.borrow().get(pattern).cloned())?;
        let parser = RegexParser::new(Some(self));
        let entry = entries
            .iter()
            .find(|entry| parser.plan_inputs_still_hold(&entry.inputs))?;
        let plan = super::regex_plan_codec::decode_plan(&entry.plan)?;
        let _ = plan.derived.plan_inputs.set(Arc::clone(&entry.inputs));
        crate::regex_syntax::plan_inputs::merge(Some(&entry.inputs));
        crate::vm::vm_stats::record_regex_stored_plan();
        Some(plan)
    }

    /// `MUTSU_PRECOMP_VERIFY`: a served stored plan must encode exactly as a
    /// fresh parse of the same text in the same package does. The fresh parse
    /// takes the path a miss without a stored plan takes (the tree lowerer,
    /// then the parser), which is also how the stored plan was made: the two
    /// paths spell some patterns differently (the lowerer drops an empty
    /// `''`, the parser keeps it as a zero-width token) with the same meaning.
    // Cost: O(1) with verify off; one parse and two encodings with it on.
    pub(super) fn verify_stored_rule_plan(&self, pattern: &str, stored: &RegexPattern) {
        if !super::module_bytecode::verify_enabled() {
            return;
        }
        let fresh = super::regex_parse_ltm::lower_static_execution_pattern(pattern).or_else(|| {
            self.parse_regex_uncached(pattern, super::regex_parse::RegexParseMode::Match)
        });
        let encode = |p: &RegexPattern| super::regex_plan_codec::encode_plan(p);
        let same = fresh
            .as_ref()
            .is_some_and(|fresh| encode(fresh).is_some() && encode(fresh) == encode(stored));
        if !same {
            eprintln!(
                "precomp verify: the stored plan of regex {pattern:?} in {} differs from a fresh parse",
                self.current_package_sym().as_str()
            );
            std::process::exit(70);
        }
    }
}

/// Make `plans` available to this thread's parses.
// Cost: O(p), p = the plans' total text length.
fn install(plans: Vec<StoredPlan>) {
    STORED.with(|s| {
        let mut s = s.borrow_mut();
        for plan in plans {
            s.entry(plan.text.into_boxed_str())
                .or_default()
                .push(Rc::new(StoredEntry {
                    inputs: Arc::new(plan.inputs),
                    plan: plan.plan,
                }));
        }
    });
}

impl crate::runtime::type_state::TypeState {
    /// At the start of a module load whose compile may be cached: install the
    /// module's stored plans if an intact file holds them, or else return the
    /// session that writes them once the mainline has run.
    // Cost: O(n), n = size of the plans file; O(1) when there is none.
    pub(crate) fn begin_rule_plans(
        &self,
        source_path: &std::path::Path,
        source_text: &str,
    ) -> Option<RulePlanSession> {
        let source_hash = crate::precomp::content_hash(source_text.as_bytes());
        if let Some(body) = crate::precomp::plan_file::load_plans(source_path, source_hash)
            && let Ok((plans, _)) = bincode::serde::decode_from_slice::<Vec<StoredPlan>, _>(
                &body,
                crate::precomp::decode_config(),
            )
        {
            install(plans);
            return None;
        }
        Some(RulePlanSession {
            source_path: source_path.to_path_buf(),
            source_hash,
            before: Arc::clone(&self.routines().token_defs),
        })
    }
}
