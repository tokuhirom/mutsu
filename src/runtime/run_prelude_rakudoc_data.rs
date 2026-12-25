//! `$=data`, the text of a unit's `=data` blocks, as a `Hashray`.
//!
//! `Hashray` is rakudo's class for it: a block with a `:key` is a value of its
//! Hash part, any other one an element of its Array part. Both are real Raku
//! source, injected into a compunit that reads `$=data` or names the class,
//! like the other source preludes (`run_prelude_hash_ordered`). The variable is
//! a lexical of the unit, so a routine of a module and an `EVAL` read the
//! blocks of their own text.

use super::source_code_text::CodeText;
use super::*;

const HASHRAY_PRELUDE: &str = r#"
class GLOBAL::Hashray does Iterable {
    has %.Hash handles <
        AT-KEY ASSIGN-KEY BIND-KEY EXISTS-KEY DELETE-KEY Map
        keys kv pairs anti-pairs
    >;
    has @.Array handles <
        AT-POS ASSIGN-POS BIND-POS EXISTS-POS DELETE-POS List
        values push pop shift unshift splice slice iterator
    >;
}
"#;

/// Its variable is renamed to `=data`, which no source can declare.
const DATA_PRELUDE: &str = r#"
my $data := do {
    my %parts := __mutsu_rakudoc_data();
    Hashray.new(Hash => %(%parts<Hash>), Array => @(%parts<Array>))
};
"#;

/// The statements of `src`, parsed once per process by the caller's cell.
// Cost: O(n), n = length of `src`.
fn parsed(src: &str) -> Vec<Stmt> {
    crate::runtime::prelude_source::parse_prelude_source(src)
        .map(|(stmts, _)| stmts)
        .unwrap_or_default()
}

/// Prepend the `Hashray` class to a unit that names it or reads `$=data`, and
/// the declaration of `$=data` to one that reads it.
// Cost: O(n) in the source scan, n = source bytes; the parse is once per process.
pub(super) fn inject_rakudoc_data_prelude(source: &CodeText<'_>, stmts: &mut Vec<Stmt>) {
    use std::sync::OnceLock;
    static HASHRAY: OnceLock<Vec<Stmt>> = OnceLock::new();
    static DATA: OnceLock<Vec<Stmt>> = OnceLock::new();
    let reads_data = source.contains("$=data");
    let declares = source.contains_name("class Hashray") || source.contains_name("role Hashray");
    if !reads_data && (declares || !source.contains_name("Hashray")) {
        return;
    }
    let mut combined = Vec::new();
    if !declares {
        combined.extend_from_slice(HASHRAY.get_or_init(|| parsed(HASHRAY_PRELUDE)));
    }
    if reads_data {
        combined.extend_from_slice(DATA.get_or_init(|| {
            let mut stmts = parsed(DATA_PRELUDE);
            for stmt in &mut stmts {
                if let Stmt::VarDecl { name, .. } = stmt {
                    *name = "=data".to_string();
                }
            }
            stmts
        }));
    }
    combined.append(stmts);
    *stmts = combined;
}

impl Interpreter {
    /// What `Hashray.new` makes the running unit's `$=data` of.
    // Cost: O(b), b = `=data` blocks of the unit.
    pub(super) fn builtin_rakudoc_data(&mut self) -> Value {
        let mut keyed = ValueMap::default();
        let mut rest = Vec::new();
        for (key, text) in &self.declarator_docs.data_blocks {
            let text = Value::str(text.clone());
            match key {
                Some(key) => {
                    keyed.insert(key.to_string_value(), text);
                }
                None => rest.push(text),
            }
        }
        let mut parts = ValueMap::default();
        parts.insert("Hash".to_string(), Value::hash(keyed));
        parts.insert("Array".to_string(), Value::array(rest));
        Value::hash(parts)
    }
}
