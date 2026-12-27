//! `$=data`: the `=data` blocks of a compilation unit (#24238).
//!
//! Rakudo gives each unit a `Hashray`, an object that is an Array and a Hash:
//! a `=data` block adds its text to the Array part, one with `:key<k>` to the
//! Hash part. The blocks are known when the unit is parsed, so a unit that
//! reads `$=data` declares it as an ordinary lexical of its own: a routine of a
//! module keeps reading its module's, and an `EVAL` has one apart.

use super::*;
use crate::ast::Stmt;
use crate::runtime::source_code_text::CodeText;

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

/// Prepend [`HASHRAY_PRELUDE`] to a unit that reads `$=data` or names the
/// class without declaring one itself.
// Cost: O(n), n = source bytes (one substring search when absent).
pub(super) fn inject_hashray_prelude(source: &CodeText<'_>, stmts: &mut Vec<Stmt>) {
    if !(source.contains("$=data") || source.contains("Hashray"))
        || source.contains("class Hashray")
    {
        return;
    }
    use std::sync::OnceLock;
    static STMTS: OnceLock<Vec<Stmt>> = OnceLock::new();
    let prelude = STMTS.get_or_init(|| {
        crate::runtime::prelude_source::parse_prelude_source(HASHRAY_PRELUDE)
            .map(|(s, _)| s)
            .unwrap_or_default()
    });
    let mut combined = prelude.clone();
    combined.append(stmts);
    *stmts = combined;
}

impl Interpreter {
    /// Declare `$=data` at the start of a unit whose code reads it.
    // Cost: O(n), n = size of the source.
    pub(super) fn declare_unit_data(&mut self, source: &str, stmts: &mut Vec<Stmt>) {
        if !source.contains("$=data") || !CodeText::from_source(source).contains("$=data") {
            return;
        }
        let (texts, keyed) = self.unit_data_texts(source);
        let declaration = format!(
            "my $mutsu-data := Hashray.new(Array => {}, Hash => {});",
            crate::value::raku_repr::raku_value(&Value::real_array(texts)),
            crate::value::raku_repr::raku_value(&Value::hash(keyed)),
        );
        let Ok((mut declared, _)) =
            crate::runtime::prelude_source::parse_prelude_source(&declaration)
        else {
            return;
        };
        for stmt in &mut declared {
            if let Stmt::VarDecl { name, .. } = stmt {
                *name = "=data".to_string();
            }
        }
        // The declaration has no line of the unit's own.
        declared.retain(|stmt| !matches!(stmt, Stmt::SetLine(..)));
        declared.append(stmts);
        *stmts = declared;
    }

    /// The texts of the outermost `=data` blocks of `source`: in order, and
    /// by their `:key`.
    // Cost: O(n), n = size of the source.
    fn unit_data_texts(&mut self, source: &str) -> (Vec<Value>, ValueMap) {
        let mut texts = Vec::new();
        let mut keyed = ValueMap::default();
        for block in super::io_pod_blocks::read_blocks(source).0 {
            let Some((text, key)) = super::io_pod::data_block(self, &block.node) else {
                continue;
            };
            match key {
                Some(key) => {
                    keyed.insert(key, Value::str(text));
                }
                None => texts.push(Value::str(text)),
            }
        }
        (texts, keyed)
    }
}
