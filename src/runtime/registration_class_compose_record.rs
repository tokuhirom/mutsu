//! Named phase of `register_class_decl` (ADR-0019 D0): recording the
//! composed-role lists on the registry and propagating role parent classes
//! and `hides` declarations onto the class. Split out of
//! `registration_class_compose.rs` to keep that file under the repo's
//! 500-line-per-file convention.

use super::registration_class_parents::repeated_parent_error;
use super::*;

/// A class's flattened role closure with the segment of each DIRECT
/// composition moved to the front, in reverse marker order.
///
/// The flattened list is built role by role, so it reads
/// `[d1, tail(d1)..., d2, tail(d2)...]` -- the direct entries are its segment
/// markers. Reordering by segment (rather than reversing the whole list, or
/// re-deriving reachability from `role_parents`) is what keeps a role reached
/// THROUGH another one after it: `role RB does RA; class KN does RB` stays
/// `(RB, RA)`, while `class K does R1 does R2` becomes `(R2, R1)`. Anything
/// ahead of the first marker keeps its place.
///
/// The transform is its own inverse, which is what lets the one consumer that
/// needs *composition* order back -- `ordered_role_submethods_for_class`, the
/// `BUILD`/`TWEAK`/`DESTROY` walk -- recover it from the recorded list by
/// applying the same function again.
pub(crate) fn role_closure_segments_reversed(
    flattened: &[String],
    direct: &[String],
) -> Vec<String> {
    if direct.len() < 2 {
        return flattened.to_vec();
    }
    let mut segments: Vec<Vec<String>> = vec![Vec::new()];
    // A direct role only opens a new segment the first time it is seen, so a
    // duplicate composition (`does R does R`) cannot split the list into more
    // segments than there are markers to reverse.
    let mut opened: HashSet<&str> = HashSet::new();
    for role in flattened {
        if direct.iter().any(|d| d == role) && opened.insert(role.as_str()) {
            segments.push(Vec::new());
        }
        segments.last_mut().expect("never empty").push(role.clone());
    }
    let mut out = segments.remove(0);
    for segment in segments.into_iter().rev() {
        out.extend(segment);
    }
    out
}

/// How rakudo names, in an error, the role it makes of all a class does.
const COMBINED_ROLE: &str = "<anon|1>";

impl crate::runtime::type_state::TypeState {
    /// The classes that the roles of the class `name` inherit from, those of
    /// the role composed last first. Rakudo makes one role of all a class
    /// does, so a class that two of them bring is refused.
    // Cost: O(r * p), r = roles reachable from the composed ones, p = the
    // classes they inherit from.
    pub(super) fn class_parents_of_roles(
        &self,
        name: &str,
        declared: &[String],
    ) -> Result<Vec<String>, RuntimeError> {
        let registry = self.registry();
        let Some(direct) = registry.class_direct_composed_roles.get(name) else {
            return Ok(Vec::new());
        };
        let does_only = registry.class_does_only_roles.get(name);
        // `class C is R` makes a class of the role, and `does R does R` names
        // one role twice.
        let roles = direct.iter().enumerate().filter(|(at, role)| {
            let punned = declared.contains(role)
                && !does_only.as_ref().is_some_and(|roles| roles.contains(role));
            !punned && !direct[..*at].contains(role)
        });
        self.class_parents_of_role_set(roles.map(|(_, role)| role.as_str()))
    }

    /// The classes that `roles`, composed as one set, inherit from. A class
    /// that two of them bring is refused.
    // Cost: O(r * p), r = roles reachable from `roles`, p = their classes.
    pub(in crate::runtime) fn class_parents_of_role_set<'a>(
        &self,
        roles: impl Iterator<Item = &'a str>,
    ) -> Result<Vec<String>, RuntimeError> {
        let mut inherited: Vec<String> = Vec::new();
        for role in roles {
            for class in self.role_class_parents(role, &mut Vec::new())? {
                if inherited.contains(&class) {
                    return Err(repeated_parent_error(COMBINED_ROLE, &class));
                }
                inherited.push(class);
            }
        }
        Ok(inherited)
    }

    /// Puts the classes `from_roles` ([`Self::class_parents_of_roles`]) of the
    /// class `name` behind its own parents: `class C does R does S is A` with
    /// `role R is P` and `role S is Q` is `(C A Q P Any Mu)`. One that is an
    /// own parent too is refused, as rakudo refuses it.
    // Cost: O(p * c), p = parents of the class, c = `from_roles`.
    pub(super) fn place_role_parents(
        &self,
        name: &str,
        declared: &[String],
        from_roles: &[String],
    ) -> Result<(), RuntimeError> {
        if from_roles.is_empty() {
            return Ok(());
        }
        if let Some(twice) = from_roles.iter().find(|class| declared.contains(class)) {
            return Err(repeated_parent_error(name, twice));
        }
        let mut registry = self.registry_mut();
        if let Some(class_def) = registry.classes.get_mut(name) {
            let (mut placed, own): (Vec<String>, Vec<String>) = class_def
                .parents
                .drain(..)
                .partition(|parent| from_roles.contains(parent));
            placed.sort_by_key(|parent| from_roles.iter().position(|class| class == parent));
            class_def.parents = own;
            class_def.parents.append(&mut placed);
        }
        Ok(())
    }

    /// The classes `role` inherits from: its own `is` parents, then those of
    /// the roles it does. `above` holds the roles being asked.
    // Cost: O(r * p), r = roles reachable from `role`, p = their classes.
    fn role_class_parents(
        &self,
        role: &str,
        above: &mut Vec<String>,
    ) -> Result<Vec<String>, RuntimeError> {
        let base = role.split_once('[').map_or(role, |(base, _)| base);
        if above.iter().any(|asked| asked == base) {
            return Ok(Vec::new());
        }
        let registry = self.registry();
        let parents = registry.role_parents.get(base).cloned().unwrap_or_default();
        let (roles, mut classes): (Vec<String>, Vec<String>) = parents.into_iter().partition(|p| {
            self.is_role_type_name(p.split_once('[').map_or(p.as_str(), |(base, _)| base))
        });
        classes.retain(|class| registry.classes.contains_key(class));
        drop(registry);
        above.push(base.to_string());
        for parent in roles {
            for class in self.role_class_parents(&parent, above)? {
                if classes.contains(&class) {
                    return Err(repeated_parent_error(base, &class));
                }
                classes.push(class);
            }
        }
        above.pop();
        Ok(classes)
    }

    /// Record that the class `name` composes the built-in role `role` from its
    /// body (`also does Positional`), as `does Positional` in its header does.
    // Cost: O(r), r = roles recorded.
    pub(super) fn record_builtin_role(
        &mut self,
        name: &str,
        class_def: &mut ClassDef,
        role: &str,
    ) {
        let registry = self.registry();
        let recorded = |rows: &crate::runtime::registry_composed_role_table::ComposedRoleTable| {
            rows.get(name).cloned().unwrap_or_default()
        };
        let mut direct = recorded(&registry.class_direct_composed_roles);
        // The rows are in report order; recording them again reverses them.
        let mut composed = role_closure_segments_reversed(
            &recorded(&registry.class_composed_roles),
            &direct,
        );
        direct.reverse();
        drop(registry);
        if composed.iter().any(|recorded| recorded == role) {
            return;
        }
        composed.push(role.to_string());
        self.record_class_composed_roles(name, class_def, &composed, &direct);
    }

    /// Record the composed-role lists on the registry and propagate role
    /// parent classes and `hides` declarations (recursively through
    /// sub-roles) onto the class.
    pub(super) fn record_class_composed_roles(
        &mut self,
        name: &str,
        class_def: &mut ClassDef,
        composed_roles_list: &[String],
        direct_composed_roles: &[String],
    ) {
        // raku reports a class's own compositions LAST-DECLARED-FIRST --
        // `class K does R1 does R2` is `(R2, R1)` for `.^roles`,
        // `.^roles(:!transitive)` and `.^mro(:roles)` alike, the same last-wins
        // rule a `but`-mixed role follows. Rakudo keeps two lists for this:
        // `add_role` UNSHIFTS onto the `@!roles` these registry rows correspond
        // to, while composition walks a separately pushed
        // `@!roles_to_compose`. So the recorded order is flipped here, at the
        // one place both lists are written -- every reader then agrees, and the
        // built-in seeds, which `runtime_init` writes straight into the
        // registry already in report order, are not touched. The one consumer
        // that needs composition order back (`BUILD`/`TWEAK`/`DESTROY`, via
        // `ordered_role_submethods_for_class`) recovers it by applying the same
        // self-inverse transform.
        let composed_roles_list =
            role_closure_segments_reversed(composed_roles_list, direct_composed_roles);
        let direct_composed_roles: Vec<String> =
            direct_composed_roles.iter().rev().cloned().collect();
        let composed_roles_list = &composed_roles_list[..];
        let direct_composed_roles = &direct_composed_roles[..];
        // Clear stale composed roles from previous registration
        self.registry_mut().class_composed_roles.remove(name);
        if !composed_roles_list.is_empty() {
            // Propagate role parent classes to the class (recursively through sub-roles)
            // When a role `R is C1` is composed into a class, C1 becomes a parent
            {
                let mut role_stack: Vec<String> = composed_roles_list
                    .iter()
                    .map(|r| {
                        r.split_once('[')
                            .map(|(b, _)| b)
                            .unwrap_or(r.as_str())
                            .to_string()
                    })
                    .collect();
                let mut seen_roles = HashSet::new();
                while let Some(role_name) = role_stack.pop() {
                    if !seen_roles.insert(role_name.clone()) {
                        continue;
                    }
                    for rp in self.registry().role_parents_of(&role_name) {
                        let rp_base = rp.split_once('[').map(|(b, _)| b).unwrap_or(rp.as_str());
                        if self.is_role_type_name(rp_base) {
                            // It's a sub-role, recurse
                            role_stack.push(rp_base.to_string());
                        } else if self.registry().classes.contains_key(rp_base)
                            && !class_def.parents.contains(&rp)
                        {
                            class_def.parents.push(rp);
                        }
                    }
                }
            }
            self.registry_mut()
                .class_composed_roles
                .insert(name.to_string(), composed_roles_list.to_vec());
            self.registry_mut()
                .class_direct_composed_roles
                .insert(name.to_string(), direct_composed_roles.to_vec());
            // Propagate `hides` from composed roles (and sub-roles) to the class
            {
                let mut role_stack: Vec<String> = composed_roles_list
                    .iter()
                    .map(|r| {
                        r.split_once('[')
                            .map(|(b, _)| b)
                            .unwrap_or(r.as_str())
                            .to_string()
                    })
                    .collect();
                let mut seen_roles = HashSet::new();
                while let Some(role_name) = role_stack.pop() {
                    if !seen_roles.insert(role_name.clone()) {
                        continue;
                    }
                    // Hoist the clone to a `let` so the read guard drops before the
                    // registry_mut write below (read->write on the same lock deadlocks).
                    let hides_list = self.registry().role_hides.get(&role_name).cloned();
                    if let Some(hides_list) = hides_list {
                        for hidden in hides_list {
                            self.registry_mut()
                                .hidden_defer_parents
                                .entry(name.to_string())
                                .or_default()
                                .insert(hidden);
                        }
                    }
                    // Recurse into sub-roles
                    if let Some(rparents) = self.registry().role_parents.get(&role_name).cloned() {
                        for rp in rparents {
                            let rp_base = rp.split_once('[').map(|(b, _)| b).unwrap_or(rp.as_str());
                            if self.is_role_type_name(rp_base) {
                                role_stack.push(rp_base.to_string());
                            }
                        }
                    }
                }
            }
        }
    }
}
