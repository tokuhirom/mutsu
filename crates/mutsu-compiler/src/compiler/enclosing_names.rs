//! The local names visible in the compiled frames around a nested body
//! (`Compiler::enclosing_local_names`).
//!
//! A nested body (a closure, a routine) needs to know every name the frames
//! around it declare: a same-named local of its own shadows a captured binding
//! even though the outer binding has no slot in its chunk. This set used to be
//! copied into every nested compiler, so compiling a module of `c` closures
//! under a mainline of `n` names cost O(n * c) string clones and hashes.
//!
//! [`EnclosingNames`] shares instead of copying. Each nesting level adds one
//! layer holding the names its enclosing compiler's `local_map` holds, and
//! points at the enclosing compiler's own layers. The scope frames of the
//! enclosing chain are not copied either: the set holds the shared frames
//! (`Rc<ScopeFrame>`) and asks them. A frame its compiler writes afterwards is
//! copied then (`Rc::make_mut`), so the snapshot this set sees is the one it
//! was built with, as when its names were copied.

use std::collections::HashSet;
use std::rc::Rc;

use crate::lex_scope::ScopeFrame;

/// One nesting level's names, and the enclosing levels' layers.
#[derive(Debug, Clone, Default)]
struct Layer {
    names: HashSet<String>,
    outer: Option<Rc<Layer>>,
}

/// The names declared in the compiled frames around a nested body.
#[derive(Debug, Clone, Default)]
pub struct EnclosingNames {
    /// This level's layer, then (through `outer`) every enclosing level's.
    layer: Rc<Layer>,
    /// The whole scope chain around the body, outermost first. Every frame
    /// an enclosing level's set saw is in it, so only this level keeps them.
    frames: Vec<Rc<ScopeFrame>>,
}

impl EnclosingNames {
    /// The set of a body nested in a compiler whose set is `self`, whose
    /// `local_map` holds `local_names`, and whose full scope chain is
    /// `frames`. Names this body's set already holds stay in it.
    // Cost: O(l + o), l = `local_names`, o = names already in `into`.
    pub fn nested<'a>(
        &self,
        into: &mut EnclosingNames,
        local_names: impl Iterator<Item = &'a String>,
        frames: Vec<Rc<ScopeFrame>>,
    ) {
        let mut names: HashSet<String> = local_names.cloned().collect();
        names.extend(into.iter_own().cloned());
        into.layer = Rc::new(Layer {
            names,
            outer: Some(Rc::clone(&self.layer)),
        });
        into.frames = frames;
    }

    /// Whether a frame around the body declares `name`.
    // Cost: O(d + f), d = nesting levels, f = scope frames around the body.
    pub fn contains(&self, name: &str) -> bool {
        let mut layer = Some(&self.layer);
        while let Some(l) = layer {
            if l.names.contains(name) {
                return true;
            }
            layer = l.outer.as_ref();
        }
        self.frames.iter().any(|f| f.declares(name))
    }

    /// Whether the unit's own scope alone declares `name`: no nearer scope
    /// around the body has a variable of the name that could be meant instead.
    // Cost: as `contains`.
    pub fn is_of_unit_scope_only(&self, name: &str) -> bool {
        let Some((unit, nearer)) = self.frames.split_first() else {
            return false;
        };
        if !unit.declares(name) || nearer.iter().any(|f| f.declares(name)) {
            return false;
        }
        std::iter::successors(Some(&self.layer), |l| l.outer.as_ref())
            .filter(|l| l.names.contains(name))
            // The layer of the unit's compiler stands on its empty root.
            .all(|l| l.outer.as_ref().is_some_and(|root| root.outer.is_none()))
    }

    /// Every name the set holds (a name may come more than once).
    // Cost: O(1) to build the iterator; O(n) to drain, n = names held.
    pub fn iter(&self) -> impl Iterator<Item = &String> {
        std::iter::successors(Some(&self.layer), |l| l.outer.as_ref())
            .flat_map(|l| l.names.iter())
            .chain(self.frames.iter().flat_map(|f| f.all_declared_names()))
    }

    /// The names this level's own layer holds.
    fn iter_own(&self) -> impl Iterator<Item = &String> {
        self.layer.names.iter()
    }

    /// Add `names` to this level's own layer.
    // Cost: O(k), k = names added (plus a copy of this layer if it is shared).
    pub fn extend(&mut self, names: impl IntoIterator<Item = String>) {
        Rc::make_mut(&mut self.layer).names.extend(names);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn frame(names: &[&str]) -> Rc<ScopeFrame> {
        let mut f = ScopeFrame::new();
        for n in names {
            f.insert((*n).to_string(), None);
        }
        Rc::new(f)
    }

    #[test]
    fn nested_levels_see_every_enclosing_name() {
        let unit_frame = frame(&["$unit"]);
        let root = EnclosingNames::default();
        let mut sub = EnclosingNames::default();
        let locals = ["$a".to_string()];
        root.nested(&mut sub, locals.iter(), vec![Rc::clone(&unit_frame)]);
        let mut inner = EnclosingNames::default();
        let locals = ["$b".to_string()];
        sub.nested(
            &mut inner,
            locals.iter(),
            vec![unit_frame, frame(&["$blk"])],
        );
        for name in ["$unit", "$a", "$b", "$blk"] {
            assert!(inner.contains(name), "{name}");
        }
        assert!(!inner.contains("$nope"));
        assert!(inner.is_of_unit_scope_only("$unit") && sub.is_of_unit_scope_only("$unit"));
        for name in ["$b", "$blk", "$nope"] {
            assert!(!inner.is_of_unit_scope_only(name), "{name}");
        }
        assert!(!sub.contains("$b"), "an inner level's names stay its own");
        let mut all: Vec<&str> = inner.iter().map(String::as_str).collect();
        all.sort_unstable();
        all.dedup();
        assert_eq!(all, ["$a", "$b", "$blk", "$unit"]);
    }

    #[test]
    fn nested_keeps_names_already_seeded() {
        let root = EnclosingNames::default();
        let mut sub = EnclosingNames::default();
        sub.extend(["&k".to_string()]);
        root.nested(&mut sub, std::iter::empty(), Vec::new());
        assert!(sub.contains("&k"));
    }

    #[test]
    fn extend_does_not_reach_a_shared_outer_layer() {
        let mut root = EnclosingNames::default();
        root.extend(["$r".to_string()]);
        let mut sub = EnclosingNames::default();
        root.nested(&mut sub, std::iter::empty(), Vec::new());
        let mut sibling = sub.clone();
        sibling.extend(["$s".to_string()]);
        assert!(sibling.contains("$s") && sibling.contains("$r"));
        assert!(!sub.contains("$s"));
        assert!(!root.contains("$s"));
    }
}
