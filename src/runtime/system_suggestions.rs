use super::*;
use crate::runtime::rakudo_suggest;

/// The phasers rakudo's `suggest-routines` offers before its scope walk: no
/// scope declares them, yet `BEGNI` should find `BEGIN` (RT 126264).
const PHASER_CANDIDATES: &[&str] = &[
    "&BEGIN", "&CHECK", "&INIT", "&ENTER", "&LEAVE", "&KEEP", "&UNDO", "&PRE", "&POST", "&CATCH",
    "&CONTROL",
];

/// rakudo's `suggest-typename` answers these common misspellings first.
const TYPENAME_NEWBIES: &[(&str, &[&str])] = &[
    ("Integer", &["Int"]),
    ("integer", &["Int", "int"]),
    ("Float", &["Num"]),
    ("float", &["Num", "num"]),
    ("Number", &["Num"]),
    ("number", &["Num", "num"]),
    ("String", &["Str"]),
    ("string", &["Str", "str"]),
];

/// The names the setting's lexical scope holds, as rakudo's scope walk sees
/// them: each built-in routine as `&name`, and each built-in type. It is the
/// last scope every suggestion walk reaches.
// Cost: O(b) once per process, b = built-in routine and type names.
fn core_scope_names() -> &'static [String] {
    static NAMES: std::sync::OnceLock<Vec<String>> = std::sync::OnceLock::new();
    NAMES.get_or_init(|| {
        // The setting's routines, as `CORE::` lists them (#20079).
        let routines = crate::runtime::setting_routine_names::core_routine_names()
            .iter()
            .map(|name| format!("&{name}"));
        // The classes of `$*DISTRO` and its kin, which the catalog leaves out.
        let types = ["Mu", "Any", "Distro", "Kernel", "VM", "Raku", "Compiler"]
            .into_iter()
            .chain(crate::builtin_types::catalog::all_builtin_type_names())
            .chain(CORE_TYPE_NAMES.iter().copied())
            .map(str::to_string);
        let mut seen = HashSet::new();
        routines
            .chain(types)
            .filter(|name| seen.insert(name.clone()))
            .collect()
    })
}

/// A declared variable's name as the scope holds it: a scalar is recorded
/// without its `$`; arrays, hashes and code variables keep their sigil.
fn sigiled(name: &str) -> String {
    if name.starts_with(['$', '@', '%', '&']) {
        name.to_string()
    } else {
        format!("${name}")
    }
}

/// The candidates a unit's own names give, in a stable order: its variables,
/// spelled with their sigils, then its routines as `&name`.
// Cost: O(e log e), e = `extra`.
fn unit_candidates(extra: &HashSet<String>) -> Vec<String> {
    let (mut own, routines): (Vec<String>, Vec<String>) = extra
        .iter()
        .cloned()
        .partition(|name| name.starts_with(['$', '@', '%', '&']));
    own.sort();
    let mut routines: Vec<String> = routines.iter().map(|n| format!("&{n}")).collect();
    routines.sort();
    own.extend(routines);
    own
}

/// rakudo's `suggest-routines` over the scopes `walk` yields, innermost first:
/// the name is looked for as `&name`, the phasers are offered first, and the
/// suggestions lose their `&` unless the name had one.
// Cost: O(min(n, 1000) * l * m), as `rakudo_suggest::suggest`.
fn suggest_routines<'a>(name: &str, walk: impl IntoIterator<Item = &'a str>) -> Vec<String> {
    let with_sigil = name.starts_with('&');
    let sought = if with_sigil {
        name.to_string()
    } else {
        format!("&{name}")
    };
    let candidates = PHASER_CANDIDATES
        .iter()
        .copied()
        .chain(walk)
        .chain(core_scope_names().iter().map(String::as_str));
    let mut suggestions = rakudo_suggest::suggest(&sought, candidates);
    if !with_sigil {
        suggestions = suggestions
            .into_iter()
            .map(|s| s.strip_prefix('&').map(str::to_string).unwrap_or(s))
            .filter(|s| !s.is_empty())
            .collect();
    }
    let bare = |s: &str| {
        if with_sigil {
            format!("&{s}")
        } else {
            s.to_string()
        }
    };
    match sought.as_str() {
        "&length" => suggestions.extend([bare("elems"), bare("chars"), bare("codes")]),
        "&bytes" => suggestions.push(".encode($encoding).bytes".to_string()),
        "&break" => suggestions.push("last".to_string()),
        "&skip" => suggestions.push("next".to_string()),
        "&continue" => {
            suggestions.extend(["NEXT", "proceed", "succeed"].map(str::to_string));
        }
        _ => {}
    }
    suggestions
}

impl Interpreter {
    /// rakudo's `suggest-lexicals` for an undeclared variable `symbol`
    /// (sigiled, e.g. `$Foo`): every name in scope is a candidate, the
    /// declared variables first, then the program's `types`, then the
    /// setting's routines (`&print`) and types (`Int`). A differing sigil costs half an edit, so `$barf` finds
    /// `@barf` (#20056).
    // Cost: O(min(d + b, 1000) * l * m), d = declared names, b = setting names.
    pub(in crate::runtime) fn suggest_declared_vars(
        symbol: &str,
        declared: &HashSet<String>,
        types: &[String],
    ) -> Vec<String> {
        // The declarations in a stable order: the set's own order is random.
        let mut vars: Vec<String> = declared.iter().map(|name| sigiled(name)).collect();
        vars.sort();
        let candidates = vars
            .iter()
            .chain(types)
            .map(String::as_str)
            .chain(core_scope_names().iter().map(String::as_str));
        rakudo_suggest::suggest(symbol, candidates)
    }



    /// [`suggest_routine_names_including`](crate::runtime::type_state::TypeState::suggest_routine_names_including)
    /// for the analysis frontend, which has no interpreter to read a registry
    /// from (ADR-0065 S2).
    // Cost: O(min(e + b, 1000) * l * m), e = `extra`, b = setting names.
    pub(crate) fn static_routine_suggestions(name: &str, extra: &HashSet<String>) -> Vec<String> {
        let own = unit_candidates(extra);
        suggest_routines(name, own.iter().map(String::as_str))
    }


    /// rakudo's suggestion heuristic over an explicit candidate list.
    // Cost: O(min(n, 1000) * l * m), n = candidates.
    pub(crate) fn suggest_from_candidates(name: &str, candidates: &[String]) -> Vec<String> {
        rakudo_suggest::suggest(name, candidates.iter().map(String::as_str))
    }
}

impl crate::runtime::type_state::TypeState {
    /// Suggest routine names for an undeclared routine `name`: rakudo's
    /// `suggest-routines` over the program's routines and the setting. Used
    /// for X::Undeclared::Symbols `.routine_suggestion`.
    // Cost: O(min(r + b, 1000) * l * m), r = registered routines.
    pub(crate) fn suggest_routine_names(&self, name: &str) -> Vec<String> {
        self.suggest_routine_names_including(name, &HashSet::new())
    }

    /// [`suggest_routine_names`](Self::suggest_routine_names) plus names the
    /// caller knows are routines but the registry does not hold — the
    /// compilation unit's own `sub` declarations, as collected by the
    /// CHECK-time walker (`runtime/undeclared_routines.rs`). Rakudo suggests
    /// those, and without them `sub greeting {}; greetng()` reports the typo
    /// with no way to see what was meant.
    // Cost: as `suggest_routine_names`, plus e = `extra`.
    pub(crate) fn suggest_routine_names_including(
        &self,
        name: &str,
        extra: &HashSet<String>,
    ) -> Vec<String> {
        let own = unit_candidates(extra);
        let mut registered: Vec<String> = self
            .routines()
            .functions
            .keys_including_pending()
            .map(|s| format!("&{}", s.resolve()))
            .collect();
        registered.sort();
        suggest_routines(name, own.iter().chain(registered.iter()).map(String::as_str))
    }

    /// Suggest type names for an undeclared type `name`: rakudo's
    /// `suggest-typename`, its common misspellings first, then every name in
    /// scope that is not a variable or a routine. Used for
    /// X::Undeclared::Symbols `.type_suggestion`.
    // Cost: O(min(t + b, 1000) * l * m), t = registered classes.
    pub(crate) fn suggest_type_names(&self, name: &str) -> Vec<String> {
        self.suggest_type_names_including(name, &[])
    }

    /// [`suggest_type_names`](Self::suggest_type_names) plus the types of the
    /// unit being compiled, which the registry does not hold yet.
    // Cost: as `suggest_type_names`, plus e = `extra`.
    pub(crate) fn suggest_type_names_including(&self, name: &str, extra: &[String]) -> Vec<String> {
        let mut suggestions: Vec<String> = TYPENAME_NEWBIES
            .iter()
            .find(|(typo, _)| *typo == name)
            .map(|(_, alternates)| alternates.iter().map(|s| s.to_string()).collect())
            .unwrap_or_default();
        let mut registered: Vec<String> = self
            .registry()
            .classes
            .keys()
            // Rakudo looks for no name in a lexical package (`my class O`).
            .filter(|name| {
                name.split_once('\u{0}')
                    .is_none_or(|(_, member)| !crate::qualified::is_qualified_str(member))
            })
            .map(|name| super::lexical_package_keys::written_package_name(name).into_owned())
            .collect();
        registered.extend(extra.iter().cloned());
        registered.sort();
        registered.dedup();
        let candidates = registered
            .iter()
            .map(String::as_str)
            .chain(core_scope_names().iter().map(String::as_str))
            .filter(|n| !n.starts_with(['$', '%', '@', '&', ':']));
        suggestions.extend(rakudo_suggest::suggest(name, candidates));
        suggestions
    }
}
