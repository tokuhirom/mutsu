//! The user traits of a `class` or `grammar` declaration (`trait_mod:<is>`,
//! `trait_mod:<does>`). They run on the published type object, those of the
//! header before the body.

use super::*;
use crate::opcode::{DeclTraitArg, DeclTraits};
use crate::vm::vm_typedecl_ops::{parent_spelling, same_trait_spelling, user_type_trait};

/// The traits a class declaration carries, for [`Interpreter::run_class_traits`].
#[derive(Clone, Copy)]
pub(crate) struct ClassTraits<'a> {
    /// The traits the parser told from a parent (`is foo(1)`).
    pub(crate) custom: &'a DeclTraits,
    /// A parent as written, by its qualified name.
    pub(crate) spellings: &'a [(String, String)],
    pub(crate) custom_after: &'a [usize],
    pub(crate) parent_args: &'a [(String, Vec<DeclTraitArg>)],
    /// The parents, each offered to a candidate typed for it.
    pub(crate) parents: &'a [String],
    /// A forward shell carries the header's parents but not its traits; the
    /// real declaration dispatches them, once.
    pub(crate) forward_shell: bool,
}

/// The traits the body of a class applies with `also is`, each run at its
/// place in the walk of the body.
pub(crate) struct AlsoTraits<'a> {
    traits: Option<ClassTraits<'a>>,
    /// Those with an argument, in source order, still to run.
    custom: std::slice::Iter<'a, (String, Option<DeclTraitArg>)>,
    /// The names the body gave the class that are not a known type.
    names: Vec<String>,
    /// A trait of the body was refused: the declaration leaves no trace.
    pub(crate) refused: bool,
}

impl<'a> AlsoTraits<'a> {
    /// A body that runs no trait.
    pub(crate) fn none() -> Self {
        AlsoTraits {
            traits: None,
            custom: [].iter(),
            names: Vec::new(),
            refused: false,
        }
    }

    /// The names no handler took: each may be a type the body made.
    pub(crate) fn into_names(self) -> Vec<String> {
        self.names
    }
}

impl<'a> ClassTraits<'a> {
    /// The header's traits, and those of the body, whose places `body_plan`
    /// marks; `names` are the body's that name no known type.
    // Cost: O(b + p * n), b = `body_plan`, p = the parents, n = `body_parents`.
    pub(crate) fn split(
        self,
        body_plan: &[crate::opcode::ClassBodyOp],
        body_parents: &[String],
        names: Vec<String>,
    ) -> (ClassTraits<'a>, Vec<String>, AlsoTraits<'a>) {
        let in_body = body_plan
            .iter()
            .filter(|op| {
                matches!(
                    op,
                    crate::opcode::ClassBodyOp::AlsoIs {
                        has_argument: true,
                        ..
                    }
                )
            })
            .count();
        let (header, body) = self
            .custom
            .split_at(self.custom.len().saturating_sub(in_body));
        // The body may repeat a trait of the header; the header's comes first.
        let mut parents = self.parents.to_vec();
        for parent in body_parents {
            if let Some(last) = parents.iter().rposition(|p| p == parent) {
                parents.remove(last);
            }
        }
        let also = AlsoTraits {
            traits: Some(self),
            custom: body.iter(),
            names,
            refused: false,
        };
        let header = ClassTraits {
            custom: header,
            parents: &[],
            ..self
        };
        (header, parents, also)
    }
}

/// Take the names out of `names`, the unknown parents of a class the body
/// repeats, that the header writes too: a name stands there once more than in
/// `body_parents`.
// Cost: O(n * b), n = `names`, b = `body_parents`.
pub(crate) fn take_header_repeats(names: &mut Vec<String>, body_parents: &[String]) -> Vec<String> {
    let mut left = body_parents.to_vec();
    let mut of_header = Vec::new();
    // The body's are the last ones.
    for index in (0..names.len()).rev() {
        match left.iter().position(|parent| *parent == names[index]) {
            Some(of_body) => {
                left.swap_remove(of_body);
            }
            None => of_header.push(names.remove(index)),
        }
    }
    of_header.reverse();
    of_header
}

impl Interpreter {
    /// Run the trait an `also is name` of the class `class` applies. A name
    /// that is or may yet become a type stays for the end of the body.
    // Cost: as [`Self::run_class_traits`] for one trait.
    pub(crate) fn run_also_trait(
        &mut self,
        class: &str,
        name: &str,
        has_argument: bool,
        also: &mut AlsoTraits<'_>,
    ) -> Result<(), RuntimeError> {
        let Some(traits) = also.traits else {
            return Ok(());
        };
        if has_argument {
            let Some(entry) = also.custom.next() else {
                return Ok(());
            };
            let one = ClassTraits {
                custom: std::slice::from_ref(entry),
                parents: &[],
                ..traits
            };
            let run = self.run_class_traits(class, &one, &[]);
            also.refused = run.is_err();
            return run;
        }
        let place = also.names.iter().position(|parent| {
            parent == name || parent_spelling(traits.spellings, parent) == Some(name)
        });
        let written = place.map_or(name, |i| also.names[i].as_str());
        if let Some(parent) = self.resolve_deferred_body_parent(class, written) {
            self.types.note_body_parent(class, parent);
            return Ok(());
        }
        let Some(place) = place else { return Ok(()) };
        // A package may yet be a class, and is refused as a parent if not.
        if self.names_uninheritable(&also.names[place])
            || !(self.has_registry_or_lexical_trait_mod("trait_mod:<is>")
                || self.has_any_trait_mod_is())
        {
            return Ok(());
        }
        let parent = also.names.remove(place);
        let one = ClassTraits {
            custom: &[],
            parents: &[],
            ..traits
        };
        let run = self.run_class_traits(class, &one, &[parent]);
        also.refused = run.is_err();
        run
    }

    /// Run `traits` of the class `class`, and `deferred`, the header's unknown
    /// parents, which a trait handler may take.
    // Cost: O(t * c), t = the traits, c = the handler's candidates; excludes
    // the handlers' bodies.
    pub(crate) fn run_class_traits(
        &mut self,
        class: &str,
        traits: &ClassTraits<'_>,
        deferred: &[String],
    ) -> Result<(), RuntimeError> {
        let has_handler =
            self.has_registry_or_lexical_trait_mod("trait_mod:<is>") || self.has_any_trait_mod_is();
        if !has_handler && let Some(unknown) = user_type_trait(traits.custom) {
            return Err(self.types.unknown_parent_error(class, unknown));
        }
        let deferred = if traits.forward_shell { &[] } else { deferred };
        self.apply_type_does_traits(class, deferred)?;
        if !has_handler {
            return Ok(());
        }
        let type_obj = Value::package(Symbol::intern(class));
        for (name, arg) in traits.custom {
            // Internal markers (hoisted, ...) are not user traits.
            if name.starts_with("__")
                || crate::runtime::native_decl::is_native_type_trait(name)
                || crate::runtime::array_type_trait::is_array_type_trait(name)
                || name == crate::runtime::implementation_detail_types::TRAIT_NAME
            {
                continue;
            }
            let value = match arg {
                Some(arg) => self.eval_decl_trait_arg(arg)?,
                None => Value::TRUE,
            };
            self.offer_class_trait(class, name, Value::pair(name.clone(), value))?;
        }
        for name in deferred
            .iter()
            .filter(|entry| crate::ast::routine_trait::does_type(entry).is_none())
        {
            let spelling = parent_spelling(traits.spellings, name).unwrap_or(name);
            let args = traits
                .parent_args
                .iter()
                .find(|(key, _)| same_trait_spelling(key, name))
                .map(|(_, args)| args.as_slice());
            let named = self.deferred_trait_argument(spelling, args)?;
            self.offer_class_trait(class, name, named)?;
        }
        // `is Parent` is `trait_mod:<is>($type, Parent)`: a candidate typed for
        // the parent (`multi trait_mod:<is>(Mu:U, SomeType:U)`), more specific
        // than the one that adds a parent, runs as well (the AOP module's
        // `class Example is LoggingAspect`, `advent2011-day14`).
        for parent in traits.parents {
            let args = vec![type_obj.clone(), Value::package(Symbol::intern(parent))];
            // A block-imported candidate (ADR-8751) applies when it accepts the
            // parent; none accepting is no trait.
            if let Some(result) = self.try_lexical_trait_mod("trait_mod:<is>", &args) {
                result?;
            } else if self.typed_trait_candidate_matches("trait_mod:<is>", &args) {
                self.at_trait_time(|vm| vm.vm_call_function("trait_mod:<is>", args))?;
            }
        }
        Ok(())
    }

    /// Call `trait_mod:<is>` for the trait `name` of `class`. As in rakudo, one
    /// that no candidate accepts is an unknown parent.
    // Cost: O(c), c = the handler's candidates; excludes the handler's body.
    fn offer_class_trait(
        &mut self,
        class: &str,
        name: &str,
        named: Value,
    ) -> Result<(), RuntimeError> {
        let type_obj = Value::package(Symbol::intern(class));
        match self.vm_call_trait_mod_is(vec![type_obj, named]) {
            Err(err) if Self::is_trait_mod_no_candidate(&err) => {
                Err(self.types.unknown_parent_error(class, name))
            }
            result => result.map(|_| ()),
        }
    }
}
