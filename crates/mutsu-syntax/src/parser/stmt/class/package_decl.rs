use super::is_clause::TypeHeader;
use super::*;

use crate::ast::Stmt;
use crate::symbol::Symbol;

use super::package_unit_meta::{header_adverbs, name_only_spans, with_header};
use crate::parser::helpers::{skip_balanced_parens, ws, ws1};
use crate::parser::parse_result::{PError, PResult};
use crate::parser::stmt::{keyword, qualified_ident};

/// Build an X::Export::NameClash parse error for a symbol exported twice.
pub fn export_name_clash_error(name: &str) -> PError {
    let symbol = format!("&{}", name);
    let msg = format!("A symbol '{}' has already been exported", symbol);
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert("symbol", crate::ast::compile_error::ErrAttr::str(symbol));
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Export::NameClash"),
        attrs,
    );
    PError::fatal_with_exception(msg, Box::new(ex))
}

pub use super::package_syntax::check_pseudo_package_in_decl;

/// Parse `unit module` or `unit class` statement.
pub fn unit_module_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("unit", input).ok_or_else(|| PError::expected("unit statement"))?;
    if let Some(error) = crate::parser::stmt::decl::malformed_declarator::refusal(input) {
        return Err(error);
    }
    let (rest, _) = ws1(rest)?;
    // `unit sub f($a) { ... }`: with a block, `unit` scopes the routine as
    // `our` does (#23182). A `MAIN` without one is read before this.
    if keyword("proto", rest).is_some() {
        return super::proto_decl::proto_decl_scoped(rest, false, true);
    }
    if keyword("sub", rest).is_some() {
        let late_unit =
            super::super::simple::package_declared() || super::super::simple::in_package_body();
        return crate::parser::stmt::decl::our_routine(rest).map_err(|error| {
            match crate::parser::stmt::sub::top_level_main_semicolon_decl(input) {
                Err(late) if late_unit && late.is_fatal() => late,
                _ => error,
            }
        });
    }
    if super::unit_scope::unit_takes_block(input) {
        return crate::parser::stmt::statement(rest);
    }
    // A unit-scoped declarator after the unit has already declared a package
    // (`role R { }; unit module M;`) is too late (#18588), and so is one inside
    // the block of a package.
    if (super::super::simple::package_declared() || super::super::simple::in_package_body())
        && let Ok((_, what)) = crate::parser::stmt::ident(rest)
    {
        let after = unit_package(input, rest).map_or(rest, |(after, _)| after);
        return Err(super::unit_scope::too_late(&what, after));
    }
    unit_package(input, rest)
}

/// The package declaration of a `unit` at `input`, whose declarator starts at
/// `rest`, up to its `;`.
// Cost: O(n), n = length of the declaration.
fn unit_package<'a>(input: &str, rest: &'a str) -> PResult<'a, Stmt> {
    if let Ok((r, kind)) = crate::parser::stmt::ident(rest)
        && let Ok((name, _)) = ws1(r)
    {
        super::package_syntax::refuse_subscripted_name(name, &kind)?;
    }
    // unit class Name;
    // unit class Name is Parent does Role;
    //
    // A declarator registered through a `use`d module's `EXPORTHOW::DECLARE`
    // block (`monitor`, from the bundled `OO::Monitors`) is a package
    // declarator peer to `class` and accepts the same file-scope form —
    // `Terminal::ANSI::Virtual.rakumod` is written as
    // `unit monitor Terminal::ANSI::Virtual;`. It parses exactly like
    // `unit class` and only differs by the `__mutsu_declare_how` marker trait
    // that tells registration which HOW to attach, so both share this arm.
    let class_kw = keyword("class", rest).map(|r| (r, None));
    let declare_kw = || {
        super::super::simple::declare_keyword_names()
            .into_iter()
            // Role-kind slang declarators belong to the `unit role` arm below.
            .filter(|kw| !super::super::simple::declare_keyword_is_role(kw))
            .find_map(|kw| keyword(&kw, rest).map(|r| (r, Some(kw))))
    };
    if let Some((r, declare_how)) = class_kw.or_else(declare_kw) {
        let (r, _) = ws1(r)?;
        let name_start = r;
        let (r, name) = crate::parser::stmt::sub::declared_or_known_name(r)?;
        let name_spans = name_only_spans(name_start, r);
        check_pseudo_package_in_decl(&name)?;
        // Optional type adverbs (:ver<...>, :auth<...>, :api<...>)
        let (r, traits) = parse_declarator_traits(r)?;
        let (r, _) = ws(r)?;
        let header = header_adverbs(traits);
        // Parse `is Parent` and `does Role` clauses before the semicolon
        let mut head = TypeHeader::default();
        let mut does_parents = Vec::new();
        let mut hidden_parents = Vec::new();
        let mut r = r;
        loop {
            // A slang's own trait (`trait_mod:sym<for>`) is tried first (#13370).
            if let Some(e) = crate::parser::stmt::simple::trait_mod_hook(r) {
                return Err(e);
            }
            if let Some(r2) = crate::parser::stmt::will_complain::header_clause(
                r,
                "a class",
                &mut head.written,
                Some(&mut head.custom_traits),
            )? {
                r = r2;
                continue;
            }
            if let Some(r2) = keyword("is", r) {
                r = head.is_clause(r2, &name, name_start)?;
                continue;
            }
            if let Some(r2) = keyword("does", r) {
                crate::parser::stmt::decl::malformed_declarator::require_role_name(r2)?;
                let (r2, _) = ws1(r2)?;
                let (r2, role_name) = qualified_ident(r2)?;
                let (r2, _) = ws(r2)?;
                let (r2, bracket_suffix) = parse_optional_bracket_suffix(r2)?;
                let full_name = format!("{}{}", role_name, bracket_suffix);
                if let Some(exprs) = super::class_decl::parse_bracket_arg_exprs(bracket_suffix) {
                    head.parent_args.push((full_name.clone(), exprs));
                }
                super::class_decl::note_parent(
                    &mut head.written,
                    crate::ast::routine_trait::ParentKind::Does,
                    &full_name,
                    &head.parent_args,
                );
                head.parents.push(full_name.clone());
                does_parents.push(full_name);
                let (r2, _) = ws(r2)?;
                r = r2;
                continue;
            }
            if let Some(r2) = keyword("hides", r) {
                let (r2, _) = ws1(r2)?;
                let (r2, parent) = qualified_ident(r2)?;
                let (r2, _) = ws(r2)?;
                let (r2, bracket_suffix) = parse_optional_bracket_suffix(r2)?;
                let full_name = format!("{}{}", parent, bracket_suffix);
                if let Some(exprs) = super::class_decl::parse_bracket_arg_exprs(bracket_suffix) {
                    head.parent_args.push((full_name.clone(), exprs));
                }
                super::class_decl::note_parent(
                    &mut head.written,
                    crate::ast::routine_trait::ParentKind::Hides,
                    &full_name,
                    &head.parent_args,
                );
                head.parents.push(full_name.clone());
                hidden_parents.push(full_name);
                let (r2, _) = ws(r2)?;
                r = r2;
                continue;
            }
            break;
        }
        let TypeHeader {
            parents,
            parent_args,
            custom_traits,
            is_rw: class_is_rw,
            is_hidden,
            repr: is_repr,
            is_export,
            export_tags,
            written,
            ..
        } = head;
        // `unit class A::B::C is export;` publishes the short name `C` to the
        // importer; carry the marker the module loader reads.
        let export_tags = (is_export && name.contains("::")).then_some(export_tags);
        let r = super::package_syntax::end_of_unit_header(r, input)?;
        let mut body: Vec<Stmt> = Vec::new();
        crate::ast::routine_trait::attach(&mut body, written);
        let declarator =
            declare_how.or_else(|| super::super::simple::superseded_declarator("class"));
        // `stmt_list` parses the rest of a `unit class` as this declaration's
        // body. Register the type before returning so body methods can use the
        // fully-qualified name in a `when` matcher.
        super::super::simple::register_user_type(&name);
        // The rest of the unit is this class's: its `use`s import into it.
        super::super::simple::note_unit_package(&name, super::super::simple::PackageBody::Class);
        super::super::simple::note_type_traits(&custom_traits, parents.iter());
        return Ok((
            r,
            with_header(
                header,
                &name,
                Stmt::ClassDecl {
                    spans: name_spans,
                    name: Symbol::intern(&name),
                    name_expr: None,
                    parents,
                    class_is_rw,
                    is_hidden,
                    is_lexical: false,
                    hidden_parents,
                    does_parents,
                    repr: is_repr,
                    body,
                    language_version: super::super::simple::current_language_version(),
                    custom_traits,
                    is_unit: true,
                    is_native: false,
                    export_tags,
                    marks: crate::ast::PackageMarks {
                        declarator,
                        ..Default::default()
                    },
                    implicit_grammar_parent: false,
                    is_grammar: false,
                    decl_id: crate::ast::next_class_decl_id(),
                    parent_args,
                    body_parents: Vec::new(),
                },
            ),
        ));
    }
    // unit role Name;  — declare a role at the file scope.
    // unit role Name is export does OtherRole;  — traits and composition too.
    //
    // A slang declarator whose `$*PKGDECL` is `role` (ADR-0091) is a peer of
    // `role` and takes the same file-scope form: Test::Async's own bundles are
    // written `unit test-bundle Test::Async::Base;`. It differs only by the
    // `__mutsu_declare_how` marker trait naming the keyword, so both share
    // this arm.
    let role_kw = keyword("role", rest)
        .map(|r| (r, "role".to_string()))
        .or_else(|| {
            super::super::simple::declare_keyword_names()
                .into_iter()
                .filter(|kw| super::super::simple::declare_keyword_is_role(kw))
                .find_map(|kw| keyword(&kw, rest).map(|r| (r, kw)))
        });
    if let Some((r, role_kw)) = role_kw {
        let (r, _) = ws1(r)?;
        let name_start = r;
        let (r, name) = crate::parser::stmt::sub::declared_or_known_name(r)?;
        let name_spans = name_only_spans(name_start, r);
        check_pseudo_package_in_decl(&name)?;
        let (mut r, (mut type_params, mut type_param_defs)) =
            super::role_decl::parse_optional_role_type_params(r)?;
        // Optional type adverbs (:ver<...>, :auth<...>, :api<...>).
        let (r2, adverbs) = parse_declarator_traits(r)?;
        let (r2, _) = ws(r2)?;
        let header = header_adverbs(adverbs);
        r = r2;
        // The signature may also FOLLOW the adverbs — the order Raku itself uses:
        // `unit role Algorithm::Treap:ver<0.10.3>:auth<zef:titsuki>[::KeyT];`.
        if type_params.is_empty() && r.starts_with('[') {
            let (r2, (tp, tpd)) = super::role_decl::parse_optional_role_type_params(r)?;
            let (r2, _) = ws(r2)?;
            type_params = tp;
            type_param_defs = tpd;
            r = r2;
        }
        // Optional parent/trait clauses in any order (mirrors block-form roles).
        // (name, bracket args, came-from-`is`) — see the block-form role
        // parser for why the declarator has to survive into the body (#8100).
        let mut parent_roles: Vec<(String, Option<Vec<crate::ast::Expr>>, bool)> = Vec::new();
        let mut is_export = false;
        let mut export_tags: Vec<String> = Vec::new();
        let mut role_is_rw = false;
        let mut custom_traits: Vec<(String, Option<crate::ast::Expr>)> = Vec::new();
        let mut written: Vec<crate::ast::routine_trait::RoutineTrait> = Vec::new();
        let mut parent_args: Vec<(String, Vec<crate::ast::Expr>)> = Vec::new();
        loop {
            // A slang's own trait (`trait_mod:sym<for>`) is tried first (#13370).
            if let Some(e) = crate::parser::stmt::simple::trait_mod_hook(r) {
                return Err(e);
            }
            crate::parser::stmt::will_complain::refuse(r, "role", &name)?;
            if let Some(r2) = keyword("does", r) {
                crate::parser::stmt::decl::malformed_declarator::require_role_name(r2)?;
                let (r2, _) = ws1(r2)?;
                let (r2, role_name) = qualified_ident(r2)?;
                let (r2, _) = ws(r2)?;
                let (r2, bracket_suffix) = parse_optional_bracket_suffix(r2)?;
                let (r2, _) = ws(r2)?;
                let args = super::class_decl::parse_bracket_arg_exprs(bracket_suffix);
                let full_name = format!("{}{}", role_name, bracket_suffix);
                if let Some(args) = &args {
                    parent_args.push((full_name.clone(), args.clone()));
                }
                super::class_decl::note_parent(
                    &mut written,
                    crate::ast::routine_trait::ParentKind::Does,
                    &full_name,
                    &parent_args,
                );
                parent_roles.push((full_name, args, false));
                r = r2;
                continue;
            }
            if let Some(r2) = keyword("is", r) {
                let (r2, _) = ws1(r2)?;
                // A unit role can inherit from a qualified type, for example
                // Red's `unit role MetamodelX::Red::SubModelHOW is
                // Metamodel::SubsetHOW`.  Parse the complete parent name so
                // the `::SubsetHOW` suffix is not left as a stray term.
                let (r2, trait_name) = qualified_ident(r2)?;
                if trait_name == "rw" {
                    super::class_decl::note_is(&mut written, &trait_name, None);
                    if std::mem::replace(&mut role_is_rw, true) {
                        crate::parser::stmt::decl::warn_duplicate_trait("rw", name_start);
                    }
                    let r2 = skip_balanced_parens(r2);
                    let (r2, _) = ws(r2)?;
                    r = r2;
                } else if trait_name == "export" {
                    is_export = true;
                    super::class_decl::push_export_tags(r2, &mut export_tags)?;
                    let tags = export_tags.clone();
                    super::class_decl::note_is(
                        &mut written,
                        &trait_name,
                        // Only a written tag list is an argument.
                        r2.starts_with('(')
                            .then_some(crate::ast::routine_trait::TraitArgument::ExportTags(tags)),
                    );
                    let r2 = skip_balanced_parens(r2);
                    let (r2, _) = ws(r2)?;
                    r = r2;
                } else if trait_name == "DEPRECATED" {
                    r = super::class_decl::skip_deprecation(r2)?;
                } else if r2.starts_with(['<', '(']) {
                    // `is repr<CStruct>` / `is ctype<long>` / `is mine(1)`:
                    // no dedicated field on RoleDecl, so it is recorded via
                    // custom_traits.
                    let (r3, ()) = super::class_decl::parse_custom_is_trait(
                        r2,
                        &trait_name,
                        &mut written,
                        &mut custom_traits,
                    )?;
                    let (r3, _) = ws(r3)?;
                    r = r3;
                } else {
                    // An uppercase bare name would be a parent role, but a
                    // `unit role` with parents almost always spells them with
                    // `does`, so treat everything else as a trait_mod.
                    if trait_name.starts_with(|c: char| c.is_ascii_uppercase()) {
                        super::class_decl::note_parent(
                            &mut written,
                            crate::ast::routine_trait::ParentKind::Is,
                            &trait_name,
                            &parent_args,
                        );
                        parent_roles.push((trait_name, None, true));
                    } else {
                        super::class_decl::note_is(&mut written, &trait_name, None);
                        custom_traits.push((trait_name, None));
                    }
                    let (r2, _) = ws(r2)?;
                    r = r2;
                }
                continue;
            }
            break;
        }
        let r = super::package_syntax::end_of_unit_header(r, input)?;
        super::super::simple::note_unit_role();
        // `stmt_list` parses the rest of a `unit role` as this declaration's
        // body, so make the declaration visible before that parsing starts.
        super::super::simple::register_user_type(&name);
        let is_names = parent_roles.iter().filter(|(_, _, from_is)| *from_is);
        super::super::simple::note_type_traits(&custom_traits, is_names.map(|(name, ..)| name));
        let mut body: Vec<Stmt> = Vec::new();
        for (role_name, args, from_is) in parent_roles.into_iter().rev() {
            body.insert(
                0,
                Stmt::DoesDecl {
                    name: Symbol::intern(&role_name),
                    args,
                    from_is,
                    also: false,
                },
            );
        }
        crate::ast::routine_trait::attach(&mut body, written);
        let declarator = if role_kw != "role" {
            Some(role_kw)
        } else {
            super::super::simple::superseded_declarator("role")
        };
        return Ok((
            r,
            with_header(
                header,
                &name,
                Stmt::RoleDecl {
                    spans: name_spans,
                    name: Symbol::intern(&name),
                    type_params,
                    type_param_defs,
                    is_export,
                    export_tags,
                    body,
                    is_rw: role_is_rw,
                    is_lexical: false,
                    language_version: super::super::simple::current_language_version(),
                    custom_traits,
                    decl_id: crate::ast::next_class_decl_id(),
                    marks: crate::ast::PackageMarks {
                        declarator,
                        ..Default::default()
                    },
                },
            ),
        ));
    }
    // unit grammar Name;  — declare a grammar at the file scope.
    // unit grammar Name is Parent;
    if let Some(r) = keyword("grammar", rest) {
        let (r, _) = ws1(r)?;
        let name_start = r;
        let (r, name) = crate::parser::stmt::sub::declared_or_known_name(r)?;
        let name_spans = name_only_spans(name_start, r);
        check_pseudo_package_in_decl(&name)?;
        // Consume optional type adverbs (`:ver<...>`, `:auth<...>`, `:api<...>`)
        // on the grammar name before the `is`/`does` parent clauses, e.g.
        // `unit grammar Foo:ver<0.3.8> is Bar;`. Without this, the adverb blocks
        // the `is Bar` parent from being parsed (parent silently dropped).
        let (r, traits) = parse_declarator_traits(r)?;
        let (r, _) = ws(r)?;
        let header = header_adverbs(traits);
        let mut r = r;
        let mut does_parents = Vec::new();
        let mut head = TypeHeader {
            is_grammar: true,
            ..Default::default()
        };
        loop {
            // A slang's own trait (`trait_mod:sym<for>`) is tried first (#13370).
            if let Some(e) = crate::parser::stmt::simple::trait_mod_hook(r) {
                return Err(e);
            }
            if let Some(r2) = crate::parser::stmt::will_complain::header_clause(
                r,
                "a grammar",
                &mut head.written,
                Some(&mut head.custom_traits),
            )? {
                r = r2;
                continue;
            }
            if let Some(r2) = keyword("is", r) {
                r = head.is_clause(r2, &name, name_start)?;
                continue;
            }
            if let Some(r2) = keyword("does", r) {
                crate::parser::stmt::decl::malformed_declarator::require_role_name(r2)?;
                let (r2, _) = ws1(r2)?;
                let (r2, role_name) = qualified_ident(r2)?;
                super::class_decl::note_parent(
                    &mut head.written,
                    crate::ast::routine_trait::ParentKind::Does,
                    &role_name,
                    &head.parent_args,
                );
                does_parents.push(role_name);
                let (r2, _) = ws(r2)?;
                r = r2;
                continue;
            }
            break;
        }
        let TypeHeader {
            mut parents,
            parent_args,
            custom_traits,
            is_rw,
            is_hidden,
            repr,
            is_export,
            export_tags,
            written,
            ..
        } = head;
        let export_tags = (is_export && name.contains("::")).then_some(export_tags);
        // Default parent is Grammar if no `is` clause. A module-local
        // `grammar Grammar` (qualified to `Mod::Grammar`) must still inherit the
        // built-in Grammar; only a genuine top-level `grammar Grammar` that IS
        // the built-in would self-parent, and that is dropped at registration
        // (see the self-parent filter in `exec_register_class_op`). A composed
        // role is not an `is` parent, so `unit grammar G does R;` must still
        // inherit Grammar.
        let implicit_grammar_parent = parents.is_empty();
        if implicit_grammar_parent {
            parents.push("Grammar".to_string());
        }
        parents.extend(does_parents.iter().cloned());
        let r = super::package_syntax::end_of_unit_header(r, input)?;
        // A `unit grammar` also captures the remainder of the compilation unit
        // as its body; register its name before that body is parsed.
        super::super::simple::register_user_type(&name);
        super::super::simple::note_unit_package(&name, super::super::simple::PackageBody::Grammar);
        super::super::simple::note_type_traits(&custom_traits, parents.iter());
        let mut body: Vec<Stmt> = Vec::new();
        crate::ast::routine_trait::attach(&mut body, written);
        return Ok((
            r,
            with_header(
                header,
                &name,
                Stmt::ClassDecl {
                    spans: name_spans,
                    name: Symbol::intern(&name),
                    name_expr: None,
                    parents,
                    class_is_rw: is_rw,
                    is_hidden,
                    is_lexical: false,
                    hidden_parents: vec![],
                    does_parents,
                    repr,
                    body,
                    language_version: super::super::simple::current_language_version(),
                    custom_traits,
                    is_unit: true,
                    is_native: false,
                    export_tags,
                    marks: Default::default(),
                    implicit_grammar_parent,
                    is_grammar: true,
                    decl_id: crate::ast::next_class_decl_id(),
                    parent_args,
                    body_parents: Vec::new(),
                },
            ),
        ));
    }
    // Accept both `unit module Foo;` and `unit package Foo;`
    let (rest, kind) = if let Some(r) = keyword("module", rest) {
        (r, crate::ast::PackageKind::Module)
    } else if let Some(r) = keyword("package", rest) {
        (r, crate::ast::PackageKind::Package)
    } else {
        return Err(PError::expected("'module' or 'package' after 'unit'"));
    };
    let (rest, _) = ws1(rest)?;
    let name_start = rest;
    let (rest, name) = crate::parser::stmt::sub::declared_or_known_name(rest)?;
    let name_end = rest;
    check_pseudo_package_in_decl(&name)?;
    // Consume optional type adverbs (:ver<...>, :auth<...>, :api<...>) on the
    // unit package name, e.g. `unit module Foo:ver<0.0.12>:auth<zef:bar>;`.
    let (rest, adverbs) = parse_declarator_traits(rest)?;
    let (rest, _) = ws(rest)?;
    // Consume bareword traits such as `is export` / `is rw` / custom
    // `is Foo(...)` before the terminating semicolon, e.g.
    // `unit module App::Racoco::ConfigFile is export;`.
    let (rest, traits) = parse_package_is_traits(rest)?;
    let rest = super::package_syntax::end_of_unit_header(rest, input)?;
    // The rest of the unit is this package's: its `use`s import into it.
    super::super::simple::note_unit_package(
        &name,
        match kind {
            crate::ast::PackageKind::Package => super::super::simple::PackageBody::Package,
            _ => super::super::simple::PackageBody::Module,
        },
    );
    super::super::simple::note_type_traits(&traits.custom, std::iter::empty());
    let mut body = Vec::new();
    crate::ast::routine_trait::attach(&mut body, traits.source);
    let package = Stmt::Package {
        name: Symbol::intern(&name),
        body,
        kind,
        custom_traits: traits.custom,
        is_unit: true,
        is_my: false,
        decl_id: crate::ast::next_class_decl_id(),
        // Only the name is known here; the body is the rest of the unit,
        // whose range the RakuAST conversion fills in.
        spans: name_only_spans(name_start, name_end),
    };
    // `unit module A::B::C is export;` publishes the short name `C` (the
    // package itself), as rakudo does for a qualified declarator name.
    let export_tags = traits.export_tags.filter(|_| name.contains("::"));
    Ok((
        rest,
        crate::parser::stmt::control::parsed_block::finish_package_header(
            package,
            &name,
            crate::ast::package_header::Header {
                adverbs,
                export_tags,
            },
        ),
    ))
}

pub use super::package_block::{module_stmt, package_decl, package_decl_my, package_stmt};
pub use super::package_traits::parse_package_is_traits;

#[cfg(test)]
mod unit_repr_tests;
