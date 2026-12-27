//! `Hash::Ordered`, rakudo's insertion-ordered `Hash` subclass, as real Raku
//! source.
//!
//! rakudo ships it in core (`use Hash::Ordered` answers "is a builtin type"),
//! so a program names it with no `use`: `my %h is Hash::Ordered`,
//! `class Tuple is Hash::Ordered`. mutsu's `Hash` storage deliberately has no
//! stable order, so the class keeps the key order beside the hash and answers
//! every enumeration from it; point lookups and stores go to the `Hash` it
//! inherits. The type object has no order to answer from, so it answers as
//! `Hash` does. Declared as `GLOBAL::Hash::Ordered` and injected into a compunit
//! that names it, like the other source preludes (`run_prelude_iterator`).

use super::source_code_text::CodeText;
use super::*;

const HASH_ORDERED_PRELUDE: &str = r#"
class GLOBAL::Hash::Ordered is Hash {
    has @!order;
    method !track(Mu \key) {
        @!order.push(key) unless self.Hash::EXISTS-KEY(key);
    }
    method new(*@args, *%named) {
        my \o = self.bless;
        o.STORE((|@args, |%named.pairs));
        o
    }
    method STORE(\iter, :$INITIALIZE) {
        @!order = ();
        self.Hash::STORE(());
        my @items = iter.list;
        my $i = 0;
        while $i < @items.elems {
            my \item = @items[$i];
            if item ~~ Pair {
                self.ASSIGN-KEY(item.key, item.value);
                $i++;
            }
            else {
                self.ASSIGN-KEY(item, $i + 1 < @items.elems ?? @items[$i + 1] !! Any);
                $i += 2;
            }
        }
        self
    }
    method ASSIGN-KEY(\key, Mu \value) is raw {
        self!track(key);
        self.Hash::ASSIGN-KEY(key, value)
    }
    method BIND-KEY(\key, Mu \value) is raw {
        self!track(key);
        self.Hash::BIND-KEY(key, value)
    }
    method DELETE-KEY(\key) {
        my \removed = self.Hash::DELETE-KEY(key);
        @!order = @!order.grep({ !($_ eqv key) });
        removed
    }
    method keys() { nextsame unless self.defined; [@!order] }
    method values() { nextsame unless self.defined; @!order.map({ self.AT-KEY($_) }).Seq }
    method pairs() { nextsame unless self.defined; @!order.map({ Pair.new($_, self.AT-KEY($_)) }).Seq }
    method kv() { nextsame unless self.defined; @!order.map({ |($_, self.AT-KEY($_)) }).Seq }
    method antipairs() { nextsame unless self.defined; @!order.map({ Pair.new(self.AT-KEY($_), $_) }).Seq }
    method invert() { nextsame unless self.defined; @!order.map({ self.AT-KEY($_) => $_ }).Seq }
    method iterator() { nextsame unless self.defined; self.pairs.iterator }
    method list() { nextsame unless self.defined; self.pairs.List }
    method List() { nextsame unless self.defined; self.pairs.List }
    method Seq() { nextsame unless self.defined; self.pairs }
    method map(&block) { nextsame unless self.defined; self.pairs.map(&block) }
    method grep(Mu $test) { nextsame unless self.defined; self.pairs.grep($test) }
    method first(Mu $test = True, *%a) { nextsame unless self.defined; self.pairs.first($test, |%a) }
    method raku() { nextsame unless self.defined; self.^name ~ ".new((" ~ self.pairs.map(*.raku).join(",") ~ (@!order.elems == 1 ?? "," !! "") ~ "))" }
    method perl() { self.raku }
}
"#;


/// Prepend [`HASH_ORDERED_PRELUDE`] to a program (or module) that names
/// `Hash::Ordered`. Skipped when the compunit declares its own package of
/// that name, or `use`s/`need`s the zef distribution of that name (rakudo
/// has the core type and the module side by side; the module's
/// `role Hash::Ordered` is what such a compunit means, and a class injected
/// over it, or again over the role an earlier compunit loaded, is a
/// redeclaration -- BSON::Simple). Parsed once and cached.
// Cost: O(n) in the source scan, n = source bytes; the parse is once per process.
pub(super) fn inject_hash_ordered_prelude(source: &CodeText<'_>, stmts: &mut Vec<Stmt>) {
    if !source.contains_name("Hash::Ordered")
        || source.contains_name("use Hash::Ordered")
        || source.contains_name("need Hash::Ordered")
        || source.contains_name("class Hash::Ordered")
        || source.contains_name("role Hash::Ordered")
        || source.contains_name("module Hash::Ordered")
        || source.contains_name("package Hash::Ordered")
    {
        return;
    }
    use std::sync::OnceLock;
    static HASH_ORDERED_STMTS: OnceLock<Vec<Stmt>> = OnceLock::new();
    let prelude = HASH_ORDERED_STMTS.get_or_init(|| {
        let mut stmts =
            crate::runtime::prelude_source::parse_prelude_source(HASH_ORDERED_PRELUDE)
                .map(|(s, _)| s)
                .unwrap_or_default();
        // The class is a stand-in for rakudo's setting type: marked so
        // its registration yields to a same-named role a loaded module
        // declared (`prelude_stand_in_is_shadowed`).
        for stmt in &mut stmts {
            if let Stmt::ClassDecl { custom_traits, .. } = stmt {
                custom_traits.push((crate::runtime::PRELUDE_SUB_TRAIT.to_string(), None));
            }
        }
        stmts
    });
    if prelude.is_empty() {
        return;
    }
    let mut combined = prelude.clone();
    combined.append(stmts);
    *stmts = combined;
}

impl crate::runtime::type_state::TypeState {
    /// Whether the prelude's stand-in class `name` must not be declared
    /// because a loaded module already declared a role of that name (the
    /// distribution `Hash::Ordered` reached through another module, which the
    /// source gate above cannot see: `use TOP` loads it, the compunit only
    /// writes `is Hash::Ordered`). The compunit then means the role, as in
    /// rakudo, where the module's role shadows the setting's class.
    // Cost: O(1).
    pub(crate) fn prelude_stand_in_is_shadowed(&self, name: &str) -> bool {
        self.registry().user_declared_roles.contains(name)
    }
}
