//! The declarator half of `$=pod`: each `#|` / `#=` block's concrete
//! `WHEREFORE`, built from the unit's parsed declarations.

use super::*;
use crate::ast::Stmt;
use crate::value::ValueMap;

impl Interpreter {
    /// Install the unit's declarator documentation `docs` and append the
    /// `Pod::Block::Declarator` half of `$=pod`, giving every entry the
    /// concrete routine, method, attribute or parameter object its
    /// declaration describes instead of a `Sub`/`Method`/`Attribute` type
    /// placeholder. Each such object is also recorded in `why_object_cache`,
    /// so `$=pod[$i].WHEREFORE.WHY` resolves back to that exact declarator
    /// block -- which is what `Pod::To::Man`'s `declarator2man` path tests
    /// before it renders a method, attribute or subroutine.
    pub(crate) fn add_pod_declarator_entries_from_stmts(
        &mut self,
        stmts: &[Stmt],
        docs: Vec<DocComment>,
    ) {
        self.declarator_docs.install_doc_comments(docs);
        let mut declarants = ValueMap::default();
        self.declarator_docs.lexical_types = Default::default();
        // Only a declarator block reads a declarant: a unit without one needs
        // none, and `documented` keeps the others to the documented ones,
        // since building one clones its routine's body.
        if !self.declarator_docs.doc_comment_list.is_empty() {
            let documented = DocumentedKeys::of(&self.declarator_docs.doc_comment_list);
            let mut scan = PodDeclarants {
                documented: &documented,
                package: DeclaringPackage {
                    name: "GLOBAL".to_string(),
                    storage: "GLOBAL".to_string(),
                    nth: 0,
                },
                out: &mut declarants,
                multi_counters: HashMap::new(),
                types: Default::default(),
            };
            crate::ast_visit::Visit::visit_stmts(&mut scan, stmts);
            self.declarator_docs.lexical_types = scan.types.finish();
        }
        self.add_declarator_pod_entries(&declarants);
    }
}

/// Carry a declaration's `--> T` / `returns T` constraint onto the
/// declarant value `collect_pod_declarants` synthesizes, under the same
/// `__mutsu_return_type` key a registered routine uses -- that key is what
/// `callable_return_type` (and therefore `.returns` / `.of`) reads, and
/// `Pod::To::Text`'s `signature2text` renders the `--> Bool` line from it.
fn record_declarant_return_type(env: &mut crate::env::Env, return_type: Option<&str>) {
    if let Some(rt) = return_type {
        env.insert("__mutsu_return_type".to_string(), Value::str_from(rt));
    }
}

/// The storage name of a lexical (`my`) class,
/// package or subset declared in `package`: the storage name is the one
/// its registration uses (`Compiler::declared_class_storage_name`, the
/// `my package` arm of the statement compiler, `register_subset_decl`).
/// `None` for a declaration stored under its plain name: one with no
/// stable site, a qualified one, or an `EXPORT`/`EXPORTHOW` stash.
// Cost: O(n), n = the length of the qualified name.
fn lexical_type_storage(
    stmt: &Stmt,
    package: &str,
    name: crate::symbol::Symbol,
    decl_id: u64,
) -> Option<String> {
    let bare = name.resolve();
    if decl_id == 0 || crate::qualified::is_qualified_str(&bare) {
        return None;
    }
    let is_subset = matches!(stmt, Stmt::SubsetDecl { .. });
    if matches!(stmt, Stmt::Package { .. }) && matches!(bare.as_str(), "EXPORT" | "EXPORTHOW") {
        return None;
    }
    let qualified = if crate::qualified::is_global_name(package) || (is_subset && package == "Main")
    {
        bare.clone()
    } else {
        crate::qualified::qualified(crate::symbol::Symbol::intern(package), name)
            .as_str()
            .to_string()
    };
    Some(format!("{qualified}\u{0}{decl_id}"))
}

/// The keys the unit's declarator blocks look their declarants up by
/// (`add_declarator_pod_entries`).
struct DocumentedKeys {
    keys: HashSet<String>,
    /// Whether the documentation of a parameter does not hold its declaration.
    params: bool,
}

impl DocumentedKeys {
    // Cost: O(n), n = total length of the keys in `docs`.
    fn of(docs: &[DocComment]) -> Self {
        let mut keys = HashSet::new();
        for doc in docs.iter().filter(|doc| !doc.is_anonymous) {
            keys.insert(doc.key.clone());
            keys.insert(doc.wherefore_name.clone());
        }
        Self {
            keys,
            params: docs
                .iter()
                .any(|doc| doc.kind == DocDeclKind::Param && doc.param.is_none()),
        }
    }
}

/// The keys a routine's declarant is filed under: its plain key, and -- for a
/// `multi` candidate -- the `<key>/multi.<n>` form the parser's doc table
/// (`parser::decl_doc`) uses to keep one candidate's `#|` comment from
/// overwriting its siblings'. Empty when no comment asks for either. The
/// counter map spans the whole compilation unit, exactly as the parser's
/// does, and counts undocumented candidates too, so the two agree on which
/// candidate is which.
fn routine_declarant_keys(
    documented: &DocumentedKeys,
    multi_counters: &mut HashMap<String, usize>,
    key: &str,
    is_multi: bool,
) -> Vec<String> {
    let mut keys = vec![key.to_string()];
    if is_multi {
        let counter = multi_counters.entry(key.to_string()).or_insert(0);
        keys.push(format!("{key}/multi.{counter}"));
        *counter += 1;
    }
    if !keys.iter().any(|key| documented.keys.contains(key)) {
        keys.clear();
    }
    keys
}

/// File one concrete `Parameter` per declared parameter, under the
/// `<routine key>::<param name>` key the parser's doc table scopes a `#=`
/// parameter comment by. Without these, a documented parameter's `$=pod`
/// entry falls back to the bare `Parameter` type object and its `.WHY` is
/// `Nil`.
fn collect_pod_param_declarants(owner_key: &str, param_defs: &[ParamDef], out: &mut ValueMap) {
    for def in param_defs {
        if def.name.is_empty() || def.name == "self" || def.name == "%_" {
            continue;
        }
        let sig_param = crate::value::signature::param_def_to_sig_param(def, crate::value::signature::SigHome::Routine);
        // The parser's doc table keys a parameter by its SIGILED name
        // (`$a`, or a bare `$`/`@`/`%` for an anonymous one), while
        // `ParamDef::name` drops the `$`. Rebuild the
        // source spelling from the `SigParam` so the two keys meet, and
        // join it to the owner through `qualified()` -- the memoizing
        // constructor `src/qualified.rs` exists to keep `Pkg::thing` from
        // being hand-rolled with `format!` (issue #8899).
        let sigiled = format!("{}{}", sig_param.sigil, sig_param.name);
        let key = crate::qualified::qualified(
            crate::symbol::Symbol::intern(owner_key),
            crate::symbol::Symbol::intern(&sigiled),
        );
        out.insert(
            key.as_str().to_string(),
            crate::value::signature::make_parameter_value_for_owner(
                &sig_param, owner_key, None,
            ),
        );
    }
}

/// File the declarant `stmt` itself declares, if it is a documented kind
/// of declaration (a sub, a method, an attribute) made in `package`.
/// [`PodDeclarants`] calls it for every statement of the unit.
fn record_pod_declarant(
    stmt: &Stmt,
    declaring: &DeclaringPackage,
    documented: &DocumentedKeys,
    out: &mut ValueMap,
    multi_counters: &mut HashMap<String, usize>,
) {
    let package = declaring.name.as_str();
    match stmt {
        Stmt::SubDecl {
            name,
            params,
            param_defs,
            body,
            is_rw,
            return_type,
            multi,
            ..
        } => {
            let key = format!("&{}", name.resolve());
            if documented.params {
                collect_pod_param_declarants(&key, param_defs, out);
            }
            let keys = routine_declarant_keys(documented, multi_counters, &key, *multi);
            if keys.is_empty() {
                return;
            }
            let mut sub_env = crate::env::Env::new();
            if *multi {
                sub_env.insert("__mutsu_is_multi_candidate".to_string(), Value::TRUE);
            }
            record_declarant_return_type(&mut sub_env, return_type.as_deref());
            let declarant = Value::make_sub(
                crate::symbol::Symbol::intern(package),
                *name,
                params.clone(),
                param_defs.clone(),
                body.clone(),
                *is_rw,
                sub_env,
            );
            out.extend(keys.into_iter().map(|key| (key, declarant.clone())));
        }
        Stmt::MethodDecl {
            name,
            params,
            param_defs,
            body,
            is_rw,
            is_submethod,
            return_type,
            multi,
            ..
        } => {
            let key = crate::qualified::qualified_text(package, name).as_str();
            if documented.params {
                collect_pod_param_declarants(key, param_defs, out);
            }
            let keys = routine_declarant_keys(documented, multi_counters, key, *multi);
            if keys.is_empty() {
                return;
            }
            let mut method_env = crate::env::Env::new();
            if *multi {
                method_env.insert("__mutsu_is_multi_candidate".to_string(), Value::TRUE);
            }
            method_env.insert(
                "__mutsu_callable_type".to_string(),
                Value::str_from(if *is_submethod { "Submethod" } else { "Method" }),
            );
            record_declarant_return_type(&mut method_env, return_type.as_deref());
            let mut method_params = vec!["self".to_string()];
            method_params.extend(params.iter().filter(|p| p.as_str() != "self").cloned());
            if !method_params.iter().any(|p| p == "%_") {
                method_params.push("%_".to_string());
            }
            let mut method_param_defs = vec![crate::ast::ParamDef { spans: Default::default(), trait_host: Default::default(),
                implicit_invocant: true,
                does_target: Default::default(),
                elems_exposed: Default::default(),
                elems_slipped: Default::default(),
                target: Default::default(),
                type_capture: None,
                type_capture_smiley: None,
                name: "self".to_string(),
                default: None,
                multi_invocant: true,
                required: false,
                named: false,
                named_alias: false,
                slurpy: false,
                double_slurpy: false,
                onearg: false,
                sigilless: false,
                type_constraint: None,
                literal_value: None,
                sub_signature: None,
                where_constraint: None,
                traits: Vec::new(),
                optional_marker: false,
                outer_sub_signature: None,
                code_signature: None,
                is_invocant: true,
                shape_constraints: None,
                block_param: false,
                code: Default::default(),
                trait_args: Vec::new(),
            }];
            method_param_defs.extend(
                param_defs
                    .iter()
                    .filter(|p| p.name.as_str() != "self")
                    .cloned(),
            );
            if !method_param_defs.iter().any(|p| p.name == "%_") {
                method_param_defs.push(crate::ast::ParamDef { spans: Default::default(), trait_host: Default::default(),
                    implicit_invocant: Default::default(),
                    does_target: Default::default(),
                    elems_exposed: Default::default(),
                    elems_slipped: Default::default(),
                    target: Default::default(),
                    type_capture: None,
                    type_capture_smiley: None,
                    name: "%_".to_string(),
                    default: None,
                    multi_invocant: true,
                    required: false,
                    named: true,
                    named_alias: false,
                    slurpy: true,
                    double_slurpy: false,
                    onearg: false,
                    sigilless: false,
                    type_constraint: None,
                    literal_value: None,
                    sub_signature: None,
                    where_constraint: None,
                    traits: Vec::new(),
                    optional_marker: false,
                    outer_sub_signature: None,
                    code_signature: None,
                    is_invocant: false,
                    shape_constraints: None,
                    block_param: false,
                    code: Default::default(),
                    trait_args: Vec::new(),
                });
            }
            let declarant = Value::make_sub(
                crate::symbol::Symbol::intern(package),
                *name,
                method_params,
                method_param_defs,
                body.clone(),
                *is_rw,
                method_env,
            );
            out.extend(keys.into_iter().map(|key| (key, declarant.clone())));
        }
        Stmt::HasDecl {
            name,
            sigil,
            type_constraint,
            is_public,
            is_rw,
            ..
        } => {
            let bare = name.resolve();
            let full_name = format!("{sigil}!{bare}");
            let key = crate::qualified::qualified_text(package, &full_name).as_str();
            if !documented.keys.contains(key) {
                return;
            }
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("name".to_string(), Value::str(full_name.clone()));
            attrs.insert("__mutsu_attr_name".to_string(), Value::str(bare));
            // Same accessor facts `.^attributes` reports (`$.a` documents
            // as `has Str $.a`, not `$!a`).
            attrs.insert("is_public".to_string(), Value::truth(*is_public));
            attrs.insert("has_accessor".to_string(), Value::truth(*is_public));
            attrs.insert("is_rw".to_string(), Value::truth(*is_rw));
            attrs.insert(
                "__mutsu_attr_owner".to_string(),
                Value::str(declaring.storage.clone()),
            );
            attrs.insert(
                "package".to_string(),
                Value::package(crate::symbol::Symbol::intern(&declaring.storage)),
            );
            attrs.insert(
                "type".to_string(),
                Value::package(crate::symbol::Symbol::intern(
                    type_constraint.as_deref().unwrap_or("Mu"),
                )),
            );
            // The same identity `.^attributes` gives this attribute
            // (#10004), so `$=pod[$i].WHEREFORE === Foo.^attributes[0]`.
            let identity = super::attribute_identity::AttributeIdentity {
                owner: crate::symbol::Symbol::intern(&declaring.storage),
                sigil: *sigil,
                name: *name,
            };
            let attribute = super::attribute_identity::attribute_meta_object(identity, attrs);
            out.insert(nth_key(key, declaring.nth), attribute.clone());
            out.insert(key.to_string(), attribute);
        }
        _ => {}
    }
}

/// The package a statement declares into.
struct DeclaringPackage {
    /// The name its members' comments are filed under.
    name: String,
    /// The name the package itself is registered under: another one for a
    /// lexical type.
    storage: String,
    /// `DocComment::nth` of its members.
    nth: usize,
}

/// The key the `nth` declaration documented under `key` is filed by.
// Cost: O(n), n = length of `key`.
pub(super) fn nth_key(key: &str, nth: usize) -> String {
    format!("{key}\u{0}{nth}")
}

/// Collects the declarant of every documented-kind declaration in a unit
/// (ADR-0137 visitor): nested ones too -- a `sub` declared in a block or in
/// another routine carries a `#|` block just as well, and the parser's doc
/// table numbers `multi` candidates across the whole unit, nested ones
/// included, so skipping them would shift every later candidate's key.
struct PodDeclarants<'a> {
    /// The package the current statement declares into.
    package: DeclaringPackage,
    documented: &'a DocumentedKeys,
    out: &'a mut ValueMap,
    multi_counters: HashMap<String, usize>,
    types: super::lexical_type_docs::TypeCounter,
}

impl<'ast> crate::ast_visit::Visit<'ast> for PodDeclarants<'_> {
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        crate::ast_visit::walk_stmts(self, body);
        self.types.join_same_scope(body);
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        record_pod_declarant(
            stmt,
            &self.package,
            self.documented,
            self.out,
            &mut self.multi_counters,
        );
        let name = match stmt {
            Stmt::ClassDecl { name, .. }
            | Stmt::RoleDecl { name, .. }
            | Stmt::Package { name, .. } => name,
            Stmt::EnumDecl { name, .. } | Stmt::SubsetDecl { name, .. } => {
                let nth = self.types.count(stmt, name.as_str());
                self.file_lexical_type(stmt, name.as_str(), nth);
                return crate::ast_visit::walk_stmt(self, stmt);
            }
            _ => return crate::ast_visit::walk_stmt(self, stmt),
        };
        let declared = name.resolve();
        let nested = if crate::qualified::is_qualified_str(&declared)
            || crate::qualified::is_global_name(&self.package.name)
        {
            declared
        } else {
            crate::qualified::qualified(crate::symbol::Symbol::intern(&self.package.name), *name)
                .as_str()
                .to_string()
        };
        let nth = self.types.count(stmt, &nested);
        let storage = self.file_lexical_type(stmt, &nested, nth);
        let inner = DeclaringPackage {
            storage: storage.unwrap_or_else(|| nested.clone()),
            name: nested,
            nth,
        };
        let outer = std::mem::replace(&mut self.package, inner);
        crate::ast_visit::walk_stmt(self, stmt);
        self.package = outer;
    }
}

impl PodDeclarants<'_> {
    /// File the type a lexical declaration makes as the declarant of the
    /// `nth` comment under `key`, and answer the name it is registered under.
    ///
    /// A lexical type is registered under its declaration's storage name
    /// (`Name\0<decl_id>`, ADR-0047 P1), so its declarator block's
    /// `WHEREFORE` must be that type, not a package of the bare spelling:
    /// Pod::To::Man asks `.HOW` of it and compares it with `===` to the type.
    // Cost: O(n), n = the length of the qualified name.
    fn file_lexical_type(&mut self, stmt: &Stmt, key: &str, nth: usize) -> Option<String> {
        let (name, decl_id) = match stmt {
            Stmt::ClassDecl { name, is_lexical: true, decl_id, .. }
            | Stmt::RoleDecl { name, is_lexical: true, decl_id, .. }
            | Stmt::Package { name, is_my: true, decl_id, .. }
            | Stmt::SubsetDecl { name, is_my: true, decl_id, .. } => (*name, *decl_id),
            _ => return None,
        };
        let storage = lexical_type_storage(stmt, &self.package.name, name, decl_id)?;
        // A role's later candidates share the storage of its first.
        if !matches!(stmt, Stmt::RoleDecl { .. }) {
            let declared = Value::package(crate::symbol::Symbol::intern(&storage));
            self.out.insert(key.to_string(), declared.clone());
            self.out.insert(nth_key(key, nth), declared);
        }
        Some(storage)
    }
}
