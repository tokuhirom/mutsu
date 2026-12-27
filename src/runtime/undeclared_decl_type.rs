//! The compile-time refusal of a declaration whose written type names nothing
//! (`my Foo $x`, `has Foo $.x`, `my %h{Foo}`; #23416).
//!
//! Rakudo resolves the type where the declaration is written, so the program
//! never starts, whether or not the declaration would be reached. The walk is
//! [`super::eval_type_scans::TypeArgs`], which knows which types are visible
//! at each declaration; this file decides what a constraint names and words
//! the errors.

use super::eval_type_scans::{UndeclaredType, UndeclaredTypeUse};
use super::*;

/// The setting's constant terms, which a signature may name as a value
/// (`-> True { }`, `--> pi`).
const CORE_CONSTANTS: [&str; 14] = [
    "True",
    "False",
    "Inf",
    "NaN",
    "Empty",
    "Nil",
    "IterationEnd",
    "pi",
    "\u{3c0}",
    "tau",
    "\u{3c4}",
    "e",
    "\u{1D452}",
    "i",
];

/// The type a declaration's constraint names, without its smiley, coercion
/// source, parameters and key type, or `None` for one that is not a plain
/// (possibly `::`-qualified) name: a capture `::T`, a dynamic `::($x)`, a
/// lexical class's storage name.
// Cost: O(n), n = the length of `tc`.
pub(super) fn nominal_name(tc: &str) -> Option<&str> {
    let end = tc.find(['(', '[', '{']).unwrap_or(tc.len());
    let base = crate::type_smiley::strip_type_smiley(tc[..end].trim());
    let plain = !base.is_empty()
        && crate::qualified::text_segments(base).all(|segment| {
            segment.starts_with(|c: char| c.is_alphabetic() || c == '_')
                && segment
                    .chars()
                    .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''))
        });
    plain.then_some(base)
}

/// The constraint as rakudo names it in the error: with its smiley, without
/// the coercion, parameters and key type (`Foo:D`, `Foo` for `Foo(Str)`).
// Cost: O(n), n = the length of `tc`.
fn written_name(tc: &str) -> &str {
    let end = tc.find(['(', '[', '{']).unwrap_or(tc.len());
    tc[..end].trim()
}

/// The key type of a hash constraint, `Foo` of `Int{Foo}`.
// Cost: O(n), n = the length of `tc`.
pub(super) fn written_key_type(tc: &str) -> Option<&str> {
    let (_, key) = tc.strip_suffix('}')?.split_once('{')?;
    Some(key)
}

/// Types of Rakudo's setting that mutsu does not have, or declares only for a
/// program whose source names them. A declaration may name them, so they are
/// not undeclared.
const RAKUDO_ONLY_TYPES: &[&str] = &[
    "CX",
    "ContainerDescriptor",
    "Exceptions",
    "HardRoutine",
    "JSONException",
    "MethodDispatcher",
    "MultiDispatcher",
    "Pod",
    "REPL",
    "Rakudo",
    "SignedBlob",
    "SocketType",
    "SoftRoutine",
    "Tappable",
    "UnsignedBlob",
    "WrapDispatcher",
    "X",
];

/// The same for the types in a package of the setting (the metaobject roles
/// are declared for a program whose source says `Metamodel::`).
const RAKUDO_ONLY_PACKAGED_TYPES: &str = "
    Awaitable::Handle CompUnit::PrecompilationDependency
    CompUnit::PrecompilationDependency::File CompUnit::PrecompilationId
    CompUnit::PrecompilationRepository::Default CompUnit::PrecompilationStore
    CompUnit::PrecompilationStore::File CompUnit::PrecompilationStore::FileSystem
    CompUnit::Repository::Spec Distribution::Resources
    Encoding::Encoder::TranslateNewlineWrapper IO::Path::Parts IO::Path::Spec
    IO::Socket::Async::Port-Number Metamodel::Archetypes Metamodel::ArrayType
    Metamodel::AttributeContainer Metamodel::BUILDALL Metamodel::BUILDPLAN
    Metamodel::BaseType Metamodel::BoolificationProtocol Metamodel::C3MRO
    Metamodel::CoercionHOW Metamodel::Composing Metamodel::Concretization
    Metamodel::ConcretizationCache Metamodel::Configuration
    Metamodel::ContainerSpecProtocol Metamodel::DefaultParent Metamodel::DefiniteHOW
    Metamodel::Documenting Metamodel::Explaining Metamodel::Finalization
    Metamodel::GenericHOW Metamodel::LanguageRevision Metamodel::MROBasedMethodDispatch
    Metamodel::MROBasedTypeChecking Metamodel::MetaMethodContainer
    Metamodel::MethodContainer Metamodel::MethodDelegation Metamodel::Mixins
    Metamodel::MultiMethodContainer Metamodel::MultipleInheritance Metamodel::Naming
    Metamodel::NativeHOW Metamodel::NativeRefHOW Metamodel::Nominalizable
    Metamodel::PrivateMethodContainer Metamodel::REPRComposeProtocol
    Metamodel::RoleContainer Metamodel::RolePunning Metamodel::Stashing
    Metamodel::Trusting Metamodel::TypePretense Metamodel::Versioning Rakudo::Deprecations
    Rakudo::Internals::CompilerServices Rakudo::Internals::EvalIdSource
    Rakudo::Internals::HyperBatcher Rakudo::Internals::HyperIteratorBatcher
    Rakudo::Internals::HyperJoiner Rakudo::Internals::HyperPipeline
    Rakudo::Internals::HyperProcessor Rakudo::Internals::HyperRaceSharedImpl
    Rakudo::Internals::HyperRebatcher Rakudo::Internals::HyperToIterator
    Rakudo::Internals::HyperWorkBatch Rakudo::Internals::HyperWorkStage
    Rakudo::Internals::ImplementationDetail Rakudo::Internals::IterationSet
    Rakudo::Internals::LoweredAwayLexical Rakudo::Internals::RaceToIterator
    Rakudo::Internals::ReactAwaitHandle Rakudo::Internals::ReactAwaitable
    Rakudo::Internals::ReactOneWheneverAwaitHandle
    Rakudo::Internals::RegexBoolification6cMarker Rakudo::Internals::ShapedArrayCommon
    Rakudo::Internals::SprintfHandler Rakudo::Internals::SupplySequencer
    Rakudo::IterateMoreWithPhasers Rakudo::IterateMoreWithoutPhasers
    Rakudo::IterateOneWithPhasers Rakudo::IterateOneWithoutPhasers
    Rakudo::IterateTwoWithoutPhasers Rakudo::Iterator Rakudo::Iterator::Blobby
    Rakudo::Iterator::Mappy Rakudo::Iterator::Mappy-kv-from-pairs
    Rakudo::Iterator::ShapeBranch Rakudo::Iterator::ShapeLeaf Rakudo::Metaops
    Rakudo::QuantHash Rakudo::QuantHash::Pairs Rakudo::QuantHash::Quanty-kv
    Rakudo::SlippyIterator Rakudo::Sorting Rakudo::Supply Rakudo::Supply::BlockState
    Rakudo::Supply::BlockTappable Rakudo::Supply::OneEmitTappable
    Rakudo::Supply::OneWheneverState Rakudo::Supply::OneWheneverTappable Rakudo::Unicodey
    X::Syntax::Heredoc X::Syntax::Regex::UnrecognizedBoundary X::Whatever
";

/// Whether `name` is a type of the setting that no registry or catalog has: a
/// role mutsu checks by name, or one mutsu lacks.
// Cost: O(k), k = the length of the lists; asked only of a name nothing declares.
pub(crate) fn is_setting_only_type(name: &str) -> bool {
    crate::compile_shared::is_builtin_role_name(name)
        || RAKUDO_ONLY_TYPES.contains(&name)
        || RAKUDO_ONLY_PACKAGED_TYPES
            .split_ascii_whitespace()
            .any(|known| known == name)
}

/// `message` followed by rakudo's suggestions, `. Did you mean 'Num'?`.
// Cost: O(s), s = the length of the suggestions.
pub(super) fn with_suggestions(message: String, suggestions: &[String]) -> String {
    match suggestions {
        [] => message,
        [one] => format!("{message}. Did you mean '{one}'?"),
        many => format!(
            "{message}. Did you mean any of these: '{}'?",
            many.join("', '")
        ),
    }
}

// Cost: O(s), s = the suggestions.
fn suggestion_list(suggestions: &[String]) -> Value {
    Value::array(suggestions.iter().cloned().map(Value::str).collect())
}

/// An `X::Comp::Group` with one sorrow, whose message is the sorrow's
/// followed by the panic's.
// Cost: O(m), m = the length of the messages.
fn comp_group(sorrow: Value, panic: Value, message: String) -> RuntimeError {
    let mut attrs = ValueMap::default();
    attrs.insert("sorrows".to_string(), Value::array(vec![sorrow]));
    attrs.insert("worries".to_string(), Value::array(vec![]));
    attrs.insert("panic".to_string(), panic);
    attrs.insert("message".to_string(), Value::str(message));
    RuntimeError::typed("X::Comp::Group", attrs)
}

/// The errors `sorrow` and `panic` as the one `X::Comp::Group` rakudo makes
/// of a compile that goes on after the first.
// Cost: O(m), m = the length of the messages.
pub(crate) fn comp_group_of(sorrow: RuntimeError, panic: RuntimeError) -> RuntimeError {
    let held = |error: &RuntimeError| error.exception.as_deref().cloned().unwrap_or(Value::NIL);
    let message = format!("{}\n{}\n", sorrow.message, panic.message);
    let mut group = comp_group(held(&sorrow), held(&panic), message);
    group.set_code(sorrow.code());
    group.set_line(sorrow.line());
    group.set_column(sorrow.column());
    if let Some(pos) = sorrow.parse_pos() {
        group.set_parse_pos(pos);
    }
    // The report shows each with its own place; that of an undeclared routine
    // is in its message.
    group.message = sorrow.message;
    let mut panic = panic;
    panic.set_line(None);
    group.set_grouped(vec![panic]);
    group
}

// Cost: O(a), a = the attributes.
fn exception(class: &str, attrs: &[(&str, Value)]) -> Value {
    let attrs: std::collections::HashMap<String, Value> = attrs
        .iter()
        .map(|(name, value)| (name.to_string(), value.clone()))
        .collect();
    Value::make_instance(Symbol::intern(class), attrs)
}

impl crate::runtime::type_state::TypeState {
    /// The attributes of the `X::Undeclared` for the type `symbol`, its
    /// message last.
    // Cost: the cost of `suggest_type_names`.
    fn undeclared_type_attrs(&self, symbol: &str, in_scope: &[String]) -> [(&'static str, Value); 4] {
        let suggestions = self
            .suggest_type_names_including(crate::type_smiley::strip_type_smiley(symbol), in_scope);
        let message = with_suggestions(format!("Type '{symbol}' is not declared"), &suggestions);
        [
            ("what", Value::str("Type".to_string())),
            ("symbol", Value::str(symbol.to_string())),
            ("suggestions", suggestion_list(&suggestions)),
            ("message", Value::str(message)),
        ]
    }

    /// rakudo's error for a declaration (`declarator` is its `my` / `has` /
    /// ...) typed by a name nothing declares: an `X::Comp::Group` of the
    /// `X::Undeclared` and the `Malformed my` it leads to.
    // Cost: the cost of `suggest_type_names`.
    pub(crate) fn undeclared_declaration_type(&self, constraint: &str, declarator: &str, in_scope: &[String]) -> RuntimeError {
        let symbol = written_name(constraint);
        let attrs = self.undeclared_type_attrs(symbol, in_scope);
        let message = attrs[3].1.to_string_value();
        let sorrow = exception("X::Undeclared", &attrs);
        let malformed = format!("Malformed {declarator}");
        let panic = exception(
            "X::Syntax::Malformed",
            &[
                ("what", Value::str(declarator.to_string())),
                ("message", Value::str(malformed.clone())),
            ],
        );
        comp_group(sorrow, panic, format!("{message}\n{malformed}"))
    }

    /// rakudo's `Invalid typename 'Foo'` error of class `class`, `place` being
    /// what the message says after the name.
    // Cost: the cost of `suggest_type_names`.
    fn invalid_typename(&self, class: &str, constraint: &str, place: &str, in_scope: &[String]) -> RuntimeError {
        let name = written_name(constraint);
        let suggestions = self
            .suggest_type_names_including(crate::type_smiley::strip_type_smiley(name), in_scope);
        let mut message = with_suggestions(format!("Invalid typename '{name}'{place}"), &suggestions);
        if suggestions.is_empty() && !place.is_empty() {
            message.push('.');
        }
        let mut attrs = ValueMap::default();
        attrs.insert("typename".to_string(), Value::str(name.to_string()));
        attrs.insert("suggestions".to_string(), suggestion_list(&suggestions));
        attrs.insert("message".to_string(), Value::str(message));
        RuntimeError::typed(class, attrs)
    }

    /// rakudo's refusal of `does NAME` (and `hides NAME`) where no type has
    /// the name.
    // Cost: the cost of `suggest_type_names`.
    pub(crate) fn unknown_role_error(&self, name: &str) -> RuntimeError {
        self.invalid_typename("X::InvalidType", name, "", &[])
    }

    /// The refusal of `does NAME` in the type `target`, `name` being no role: a
    /// subset cannot be composed, and anything else is unknown.
    // Cost: the cost of `suggest_type_names`.
    pub(crate) fn refused_role_error(&self, name: &str, target: &str) -> RuntimeError {
        if self.registry().subsets.contains_key(name) {
            return super::registration_class_parents::not_composable_error(name, target);
        }
        self.unknown_role_error(name)
    }

    /// Whether `name` is a class, which no `does` can name: a registered one,
    /// or a class of the setting. `Blob` and `Buf` are roles in rakudo.
    // Cost: O(m), m = the length of a setting class's MRO.
    pub(crate) fn names_a_class(&self, name: &str) -> bool {
        let registry = self.registry();
        if registry.roles.contains_key(name)
            || crate::compile_shared::is_builtin_role_name(name)
            || matches!(name, "Blob" | "Buf")
        {
            return false;
        }
        registry.classes.contains_key(name)
            || name.starts_with(char::is_uppercase)
                && crate::builtin_types::catalog::builtin_type_info(name)
                    .is_some_and(|info| info.mro.contains(&"Mu"))
    }

    /// The compile-time error for what the type scan found, at its line.
    // Cost: the cost of `suggest_type_names`.
    pub(crate) fn undeclared_type_error(&self, found: UndeclaredTypeUse) -> RuntimeError {
        let UndeclaredTypeUse {
            found,
            line,
            in_scope,
        } = found;
        let in_scope = in_scope.as_slice();
        let mut error = match found {
            UndeclaredType::Argument(name) => {
                // rakudo reports the argument as an undeclared routine (#20060).
                return super::undeclared_routines::undeclared_routines_report(vec![
                    self.undeclared_term_entry(&name, line, &Default::default()),
                ]);
            }
            UndeclaredType::Declaration {
                constraint,
                declarator,
            } => self.undeclared_declaration_type(&constraint, declarator, in_scope),
            UndeclaredType::OfTrait(constraint) => {
                self.invalid_typename("X::InvalidType", &constraint, "", in_scope)
            }
            UndeclaredType::Parameter(constraint) => self.invalid_typename(
                "X::Parameter::InvalidType",
                &constraint,
                " in parameter declaration",
                in_scope,
            ),
            UndeclaredType::Parent { child, parent } => self.unknown_parent_error(&child, &parent),
            UndeclaredType::Return(constraint) => {
                let mut attrs = ValueMap::default();
                for (name, value) in self.undeclared_type_attrs(written_name(&constraint), in_scope) {
                    attrs.insert(name.to_string(), value);
                }
                RuntimeError::typed("X::Undeclared", attrs)
            }
            UndeclaredType::NotComposable { composer, target } => {
                super::registration_class_parents::not_composable_error(&composer, &target)
            }
            UndeclaredType::NotParametric(name) => {
                super::runtime_class_query::not_parametric_error(crate::symbol::Symbol::intern(&name))
            }
            UndeclaredType::HashKey(name) => {
                let shape = "Invalid hash shape; type expected";
                let undeclared = super::undeclared_routines::undeclared_routines_report(vec![
                    self.undeclared_term_entry(&name, line, &Default::default()),
                ]);
                let message = format!("{shape}\n{}\n", undeclared.message);
                let sorrow = exception(
                    "X::Comp::AdHoc",
                    &[
                        ("payload", Value::str(shape.to_string())),
                        ("message", Value::str(shape.to_string())),
                    ],
                );
                let panic = undeclared
                    .exception
                    .as_ref()
                    .map_or(Value::NIL, |held| (**held).clone());
                comp_group(sorrow, panic, message)
            }
        };
        error.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
        if line > 0 {
            error.set_line(Some(line as usize));
        }
        error
    }
}

impl Interpreter {
    /// Whether the scope the unit is compiled in, or the setting, has a type
    /// (or anything else that may qualify a declaration) of this plain name.
    /// It errs toward "known": the declaration's own run-time check still
    /// refuses what slips through.
    // Cost: a few registry and environment probes.
    pub(super) fn may_name_declaration_type(&self, name: &str) -> bool {
        CORE_CONSTANTS.contains(&name)
            || self.has_type(name)
            || self.is_resolvable_type(name)
            || crate::vm::vm_misc_ops::is_core_raku_type(name)
            || crate::rakuast::is_registered_type_object(name)
            || self.resolve_type_in_current_package(name).is_some()
            || self.resolve_suppressed_type(name).is_some()
            || self.has_type_capture_binding(name)
            || self.is_type_alias_constant(name)
            || self.term_value(name).is_some()
            || self.term_binding(name).is_some()
            // Refused at run time as insufficiently type-like.
            || self.is_declared_package(name)
            || crate::env::global_base_contains(name)
            || self.lexicals.nested_capture_owners.last().is_some_and(|owner| {
                let resolved = self.resolve_type_name_for_owner(owner.as_str(), name.to_string());
                resolved != name && self.has_type_direct(&resolved)
            })
    }
}
