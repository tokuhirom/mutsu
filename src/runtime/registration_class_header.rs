//! ClassHOW sees only the header clauses reached by the source-order walk.
//! A nested declaration can still ask about the class surrounding it.

use super::*;
use crate::vm::vm_class_traits::ClassTraits;

pub(super) struct Header {
    pub(super) name: String,
    pub(super) parents: Vec<String>,
    pub(super) queued: Vec<String>,
}

impl super::type_state::TypeState {
    // Cost: O(1).
    pub(crate) fn note_body_parent(&mut self, class: &str, parent: String) {
        if let Some(header) = self.class_headers.last_mut()
            && header.name == class
        {
            header.parents.push(parent);
        }
    }

    // Cost: O(d), d = open class declarations.
    pub(super) fn open_header(&self, name: &str) -> Option<&Header> {
        self.class_headers.iter().rev().find(|h| h.name == name)
    }

    /// Use the same C3 merge as a finished class. There is no implicit
    /// Any until composition supplies it.
    // Cost: O(p * n), p = visible parents, n = their total MRO length.
    pub(super) fn header_mro(&self, header: &Header) -> Result<Vec<String>, RuntimeError> {
        let registry = self.registry();
        let mut lines = Vec::new();
        for parent in &header.parents {
            lines.push(registry.compute_class_mro(parent, &mut vec![header.name.clone()])?);
        }
        lines.push(header.parents.clone());
        super::registry::Registry::c3_merge(&header.name, lines)
    }
}

impl Interpreter {
    /// Merge the argument-bearing traits back into the list of parents.
    /// A bare trait is in the latter list until validation defers it.
    /// The caller pops the view on error or after running the class body.
    // Cost: O(p * (d + r) + t), p = parents, d = deferred names, r = roles,
    // t = custom traits, excluding trait dispatch.
    pub(super) fn run_class_header(
        &mut self,
        class: &str,
        header: &ClassTraits<'_>,
        deferred: &[String],
        does: &[String],
    ) -> Result<(), RuntimeError> {
        let index = self.types.class_headers.len();
        self.types.class_headers.push(Header {
            name: class.to_string(),
            parents: Vec::new(),
            queued: Vec::new(),
        });
        let mut remaining = deferred.to_vec();
        let mut positions = header.custom_after.iter().copied();
        let mut custom = header
            .custom
            .iter()
            .filter(|(n, _)| !n.starts_with("__"))
            .map(|entry| (positions.next().unwrap_or(0), entry))
            .peekable();
        let empty = ClassTraits {
            parents: &[],
            custom: &[],
            ..*header
        };
        for i in 0..=header.parents.len() {
            while let Some((_, entry)) =
                custom.next_if(|(at, _)| *at <= i || i == header.parents.len())
            {
                let one = ClassTraits {
                    custom: std::slice::from_ref(entry),
                    ..empty
                };
                self.run_class_traits(class, &one, &[])?;
            }
            let Some(parent) = header.parents.get(i) else {
                break;
            };
            if let Some(pos) = remaining.iter().position(|p| p == parent) {
                let name = remaining.remove(pos);
                self.run_class_traits(class, &empty, &[name])?;
            } else if does.contains(parent) {
                self.types.class_headers[index].queued.push(parent.clone());
            } else if parent != crate::runtime::implementation_detail_types::TRAIT_NAME {
                self.types.class_headers[index].parents.push(parent.clone());
            }
            let one = ClassTraits {
                parents: std::slice::from_ref(parent),
                ..empty
            };
            self.run_class_traits(class, &one, &[])?;
        }
        if !remaining.is_empty() {
            self.run_class_traits(class, &empty, &remaining)?;
        }
        Ok(())
    }
}
