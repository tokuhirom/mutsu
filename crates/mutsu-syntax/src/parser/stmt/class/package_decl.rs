use super::*;

use crate::ast::Stmt;
use crate::symbol::Symbol;

use super::package_unit_meta::{header_adverbs, name_only_spans, with_header};
use crate::parser::helpers::{parse_trait_angle_arg, skip_balanced_parens, ws, ws1};
use crate::parser::parse_result::{PError, PResult, opt_char};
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
    let (rest, _) = ws1(rest)?;
    // `unit sub f($a) { ... }`: with a block, `unit` scopes the routine as
    // `our` does (#23182). A `MAIN` without one is read before this.
    if keyword("proto", rest).is_some() {
        return super::proto_decl::proto_decl_scoped(rest, false, true);
    }
    if keyword("sub", rest).is_some() {
        return crate::parser::stmt::decl::our_routine(rest).map_err(|error| {
            if super::super::simple::package_declared()
                && crate::parser::stmt::sub::top_level_main_semicolon_decl(input)
                    .is_err_and(|e| e.is_fatal())
            {
                super::package_syntax::unit_scope_too_late("sub", rest)
            } else {
                error
            }
        });
    }
    // A unit-scoped declarator after the unit has already declared a package
    // (`role R { }; unit module M;`) is too late (#18588), and so is one inside
    // the block of a package.
    if (super::super::simple::package_declared() || super::super::simple::in_package_body())
        && let Ok((_, what)) = crate::parser::stmt::ident(rest)
    {
        return Err(super::package_syntax::unit_scope_too_late(&what, rest));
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
        let (r, name) = qualified_ident(r)?;
        let name_spans = name_only_spans(name_start, r);
        check_pseudo_package_in_decl(&name)?;
        // Optional type adverbs (:ver<...>, :auth<...>, :api<...>)
        let (r, traits) = parse_declarator_traits(r)?;
        let (r, _) = ws(r)?;
        let header = header_adverbs(traits);
        // Parse `is Parent` and `does Role` clauses before the semicolon
        let mut parents = Vec::new();
        let mut does_parents = Vec::new();
        let mut class_is_rw = false;
        let mut is_hidden = false;
        let mut hidden_parents = Vec::new();
        let mut parent_args: Vec<(String, Vec<crate::ast::Expr>)> = Vec::new();
        let mut is_repr: Option<String> = None;
        let mut custom_traits: Vec<(String, Option<crate::ast::Expr>)> = Vec::new();
        let mut export_tags: Option<Vec<String>> = None;
        // The header traits as written, for a parse that keeps spellings.
        let mut written: Vec<crate::ast::routine_trait::RoutineTrait> = Vec::new();
        let mut r = r;
        loop {
            // A slang's own trait (`trait_mod:sym<for>`) is tried first (#13370).
            if let Some(e) = crate::parser::stmt::simple::trait_mod_hook(r) {
                return Err(e);
            }
            if let Some(r2) = crate::parser::stmt::will_complain::header_clause(
                r,
                "a class",
                &mut written,
                Some(&mut custom_traits),
            )? {
                r = r2;
                continue;
            }
            if let Some(r2) = keyword("is", r) {
                let (r2, _) = ws1(r2)?;
                let (r2, parent) = if let Some(stripped) = r2.strip_prefix("::") {
                    let (r3, ident_part) = qualified_ident(stripped)?;
                    (r3, format!("::{}", ident_part))
                } else {
                    qualified_ident(r2)?
                };
                if parent == "rw" {
                    if std::mem::replace(&mut class_is_rw, true) {
                        crate::parser::stmt::decl::warn_duplicate_trait("rw", name_start);
                    }
                    super::class_decl::note_is(&mut written, &parent, None);
                    let (r2, _) = ws(r2)?;
                    r = r2;
                    continue;
                } else if parent == "hidden" {
                    is_hidden = true;
                    super::class_decl::note_is(&mut written, &parent, None);
                    let (r2, _) = ws(r2)?;
                    r = r2;
                    continue;
                } else if parent == "repr" {
                    // `unit class Foo is repr('CStruct');` / `is repr<CStruct>;`
                    if r2.starts_with('<') {
                        let (r3, repr_val) = parse_trait_angle_arg(r2)?;
                        is_repr = Some(repr_val);
                        let (r3, _) = ws(r3)?;
                        r = r3;
                        continue;
                    }
                    if let Some(inner) = r2.strip_prefix('(') {
                        let end = inner.find(')').unwrap_or(inner.len());
                        let repr_val = inner[..end].trim().trim_matches('\'').trim_matches('"');
                        is_repr = Some(repr_val.to_string());
                    }
                    let r2 = skip_balanced_parens(r2);
                    let (r2, _) = ws(r2)?;
                    r = r2;
                    continue;
                } else if parent.starts_with(|c: char| c.is_ascii_uppercase())
                    || parent.starts_with("::")
                {
                    // Uppercase / indirect name is a superclass (possibly
                    // parametric, e.g. `is Foo[Int]`).
                    let (r2, bracket_suffix) = parse_optional_bracket_suffix(r2)?;
                    let full_name = format!("{}{}", parent, bracket_suffix);
                    if let Some(exprs) = super::class_decl::parse_bracket_arg_exprs(bracket_suffix)
                    {
                        parent_args.push((full_name.clone(), exprs));
                    }
                    super::class_decl::note_parent(
                        &mut written,
                        crate::ast::routine_trait::ParentKind::Is,
                        &full_name,
                        &parent_args,
                    );
                    parents.push(full_name);
                    let (r2, _) = ws(r2)?;
                    r = r2;
                    continue;
                }
                // A lowercase `is` name on a `unit class` is a trait
                // (`export`, `DEPRECATED`, `ctype<...>`, a custom trait_mod,
                // ...), NOT a parent class. Record name + angle/paren
                // argument (if any) as a custom trait rather than mis-recording
                // it as a superclass.
                if r2.starts_with('<') {
                    let (r3, arg) = parse_trait_angle_arg(r2)?;
                    super::class_decl::note_is(
                        &mut written,
                        &parent,
                        Some(crate::ast::routine_trait::TraitArgument::Words(arg.clone())),
                    );
                    custom_traits.push((
                        parent.clone(),
                        Some(crate::parser::helpers::trait_angle_arg_expr(&arg)),
                    ));
                    let (r3, _) = ws(r3)?;
                    r = r3;
                    continue;
                }
                // `unit class A::B::C is export;` publishes the short name `C`
                // to the importer; carry the marker the module loader reads.
                if parent == "export" && name.contains("::") {
                    let mut tags = Vec::new();
                    super::class_decl::push_export_tags(r2, &mut tags)?;
                    export_tags = Some(tags);
                }
                // A header trait the declaration has no field for: kept in the
                // record with its written argument, which the parser then skips.
                if parent != "export" {
                    let (_, argument) = super::class_decl::trait_argument(r2);
                    crate::ast::routine_trait::note(&mut written, || match argument {
                        Ok(argument) => crate::ast::routine_trait::RoutineTrait::Is {
                            name: parent.clone(),
                            argument,
                        },
                        Err(()) => crate::ast::routine_trait::RoutineTrait::Unsupported(format!(
                            "is {parent}(...)"
                        )),
                    });
                }
                let r2 = skip_balanced_parens(r2);
                let (r2, _) = ws(r2)?;
                r = r2;
                continue;
            }
            if let Some(r2) = keyword("does", r) {
                let (r2, _) = ws1(r2)?;
                let (r2, role_name) = qualified_ident(r2)?;
                let (r2, _) = ws(r2)?;
                let (r2, bracket_suffix) = parse_optional_bracket_suffix(r2)?;
                let full_name = format!("{}{}", role_name, bracket_suffix);
                if let Some(exprs) = super::class_decl::parse_bracket_arg_exprs(bracket_suffix) {
                    parent_args.push((full_name.clone(), exprs));
                }
                super::class_decl::note_parent(
                    &mut written,
                    crate::ast::routine_trait::ParentKind::Does,
                    &full_name,
                    &parent_args,
                );
                parents.push(full_name.clone());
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
                    parent_args.push((full_name.clone(), exprs));
                }
                super::class_decl::note_parent(
                    &mut written,
                    crate::ast::routine_trait::ParentKind::Hides,
                    &full_name,
                    &parent_args,
                );
                parents.push(full_name.clone());
                hidden_parents.push(full_name);
                let (r2, _) = ws(r2)?;
                r = r2;
                continue;
            }
            break;
        }
        let (r, _) = opt_char(r, ';');
        let mut body: Vec<Stmt> = Vec::new();
        crate::ast::routine_trait::attach(&mut body, written);
        let declarator =
            declare_how.or_else(|| super::super::simple::superseded_declarator("class"));
        // `stmt_list` parses the rest of a `unit class` as this declaration's
        // body. Register the type before returning so body methods can use the
        // fully-qualified name in a `when` matcher.
        super::super::simple::register_user_type(&name);
        // The rest of the unit is this class's: its `use`s import into it.
        super::super::simple::note_unit_package(&name, false);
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
        let (r, name) = qualified_ident(r)?;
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
                } else if r2.starts_with('<') {
                    // `is repr<CStruct>` / `is ctype<long>` — angle-bracket
                    // trait argument (no dedicated field on RoleDecl, so it
                    // is recorded via custom_traits like an unrecognized
                    // `is` trait with a parenthesized argument).
                    let (r3, arg) = parse_trait_angle_arg(r2)?;
                    super::class_decl::note_is(
                        &mut written,
                        &trait_name,
                        Some(crate::ast::routine_trait::TraitArgument::Words(arg.clone())),
                    );
                    custom_traits.push((
                        trait_name,
                        Some(crate::parser::helpers::trait_angle_arg_expr(&arg)),
                    ));
                    let (r3, _) = ws(r3)?;
                    r = r3;
                } else {
                    // Unknown lowercase trait: skip any parenthesized argument.
                    // An uppercase bare name would be a parent role, but a
                    // `unit role` with parents almost always spells them with
                    // `does`, so treat everything else as a skipped trait_mod.
                    let has_parens = r2.starts_with('(');
                    let r2 = skip_balanced_parens(r2);
                    if !has_parens && trait_name.starts_with(|c: char| c.is_ascii_uppercase()) {
                        super::class_decl::note_parent(
                            &mut written,
                            crate::ast::routine_trait::ParentKind::Is,
                            &trait_name,
                            &parent_args,
                        );
                        parent_roles.push((trait_name, None, true));
                    } else {
                        crate::ast::routine_trait::note(&mut written, || {
                            if has_parens {
                                crate::ast::routine_trait::RoutineTrait::Unsupported(format!(
                                    "is {trait_name}(...)"
                                ))
                            } else {
                                crate::ast::routine_trait::RoutineTrait::Is {
                                    name: trait_name.clone(),
                                    argument: None,
                                }
                            }
                        });
                        custom_traits.push((trait_name, None));
                    }
                    let (r2, _) = ws(r2)?;
                    r = r2;
                }
                continue;
            }
            break;
        }
        let (r, _) = opt_char(r, ';');
        // `stmt_list` parses the rest of a `unit role` as this declaration's
        // body, so make the declaration visible before that parsing starts.
        super::super::simple::register_user_type(&name);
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
        let (r, name) = qualified_ident(r)?;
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
        let mut parents = Vec::new();
        let mut does_parents = Vec::new();
        let mut is_parent_count = 0usize;
        let mut written: Vec<crate::ast::routine_trait::RoutineTrait> = Vec::new();
        let mut custom_traits: Vec<(String, Option<crate::ast::Expr>)> = Vec::new();
        let parent_args: Vec<(String, Vec<crate::ast::Expr>)> = Vec::new();
        loop {
            // A slang's own trait (`trait_mod:sym<for>`) is tried first (#13370).
            if let Some(e) = crate::parser::stmt::simple::trait_mod_hook(r) {
                return Err(e);
            }
            if let Some(r2) = crate::parser::stmt::will_complain::header_clause(
                r,
                "a grammar",
                &mut written,
                Some(&mut custom_traits),
            )? {
                r = r2;
                continue;
            }
            if let Some(r2) = keyword("is", r) {
                let (r2, _) = ws1(r2)?;
                let (r2, parent) = if let Some(stripped) = r2.strip_prefix("::") {
                    let (r3, ident_part) = qualified_ident(stripped)?;
                    (r3, format!("::{}", ident_part))
                } else {
                    qualified_ident(r2)?
                };
                super::class_decl::note_parent(
                    &mut written,
                    crate::ast::routine_trait::ParentKind::Is,
                    &parent,
                    &parent_args,
                );
                parents.push(parent);
                is_parent_count += 1;
                let (r2, _) = ws(r2)?;
                r = r2;
                continue;
            }
            if let Some(r2) = keyword("does", r) {
                let (r2, _) = ws1(r2)?;
                let (r2, role_name) = qualified_ident(r2)?;
                super::class_decl::note_parent(
                    &mut written,
                    crate::ast::routine_trait::ParentKind::Does,
                    &role_name,
                    &parent_args,
                );
                parents.push(role_name.clone());
                does_parents.push(role_name);
                let (r2, _) = ws(r2)?;
                r = r2;
                continue;
            }
            break;
        }
        // Default parent is Grammar if no `is` clause. A module-local
        // `grammar Grammar` (qualified to `Mod::Grammar`) must still inherit the
        // built-in Grammar; only a genuine top-level `grammar Grammar` that IS
        // the built-in would self-parent, and that is dropped at registration
        // (see the self-parent filter in `exec_register_class_op`). A composed
        // role is not an `is` parent, so `unit grammar G does R;` must still
        // inherit Grammar.
        let implicit_grammar_parent = is_parent_count == 0;
        if implicit_grammar_parent {
            parents.push("Grammar".to_string());
        }
        let (r, _) = opt_char(r, ';');
        // A `unit grammar` also captures the remainder of the compilation unit
        // as its body; register its name before that body is parsed.
        super::super::simple::register_user_type(&name);
        super::super::simple::note_unit_package(&name, false);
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
                    class_is_rw: false,
                    is_hidden: false,
                    is_lexical: false,
                    hidden_parents: vec![],
                    does_parents,
                    repr: None,
                    body,
                    language_version: super::super::simple::current_language_version(),
                    custom_traits,
                    is_unit: true,
                    is_native: false,
                    export_tags: None,
                    marks: Default::default(),
                    implicit_grammar_parent,
                    is_grammar: true,
                    decl_id: crate::ast::next_class_decl_id(),
                    parent_args: Vec::new(),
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
    let (rest, name) = qualified_ident(rest)?;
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
    let (rest, _) = opt_char(rest, ';');
    // The rest of the unit is this package's: its `use`s import into it.
    super::super::simple::note_unit_package(&name, true);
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
