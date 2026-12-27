//! "Useless declaration of a has-scoped method in the mainline": rakudo's
//! worry about a `method`, `token`, `regex` or `rule` that no class-like
//! package is there to take (#24636).
//!
//! The declarator parsers note each such declaration with its place; the
//! notes become worries when the unit has parsed (`unit_passes`), because an
//! attempt of the parser that is read again notes the same place again.

use std::cell::{Cell, RefCell};

use super::fatal_worries::{Kind, Worry};
use super::stmt::simple::PackageBody;

/// A declaration that no class takes.
struct Useless {
    file: Option<String>,
    at: u32,
    line: i64,
    name: String,
    /// Whether it is the method of `my $.a`.
    accessor: bool,
    /// The package the declaration is in.
    place: &'static str,
}

impl Useless {
    /// The worry's text, broken where rakudo breaks it.
    // Cost: O(n), n = length of the name.
    fn message(&self) -> String {
        let Useless { name, place, .. } = self;
        let question = match *place {
            "the mainline" => "Did you\nmean ",
            _ => "Did you mean\n",
        };
        format!(
            "Useless declaration of a has-scoped method in {place}. {question}'my method {name}'?"
        )
    }
}

thread_local! {
    static NOTED: RefCell<Vec<Useless>> = const { RefCell::new(Vec::new()) };
    static ANONYMOUS: Cell<bool> = const { Cell::new(false) };
}

/// Read an `anon` declaration, whose name declares nothing.
// Cost: O(1) over `read`.
pub(in crate::parser) fn unnoted<T>(read: impl FnOnce() -> T) -> T {
    let outer = ANONYMOUS.with(|anonymous| anonymous.replace(true));
    let result = read();
    ANONYMOUS.with(|anonymous| anonymous.set(outer));
    result
}

/// Note the has-scoped method or regex whose name `written` starts at `start`,
/// unless the package around it is one that has methods.
// Cost: O(n), n = length of the name, plus the line lookup, for a declaration
// that no class takes; O(1) for any other.
pub(in crate::parser) fn note(start: &str, written: &str) {
    note_method(start, written, false);
}

/// Note the accessor that `my $.a` makes when no class takes it. `variable`
/// starts at the sigil.
// Cost: as `note`.
pub(in crate::parser) fn note_accessor(variable: &str) {
    let Some(name) = variable.get(1..).and_then(|rest| rest.strip_prefix('.')) else {
        return;
    };
    if let Ok((_, name)) = super::stmt::parse_raku_ident(name) {
        note_method(variable, name, true);
    }
}

// Cost: as `note`.
fn note_method(start: &str, written: &str, accessor: bool) {
    if ANONYMOUS.with(Cell::get) {
        return;
    }
    let place = match super::stmt::simple::innermost_package_body() {
        Some(PackageBody::Module) => "a module",
        Some(PackageBody::Package) => "a package",
        Some(_) => return,
        None => "the mainline",
    };
    let at = super::primary::source_span(start, start).from;
    if at == u32::MAX {
        return;
    }
    let useless = Useless {
        file: super::stmt::simple::parser_source_file(),
        at,
        line: super::primary::current_line_number(start),
        name: written.to_string(),
        accessor,
        place,
    };
    NOTED.with(|noted| noted.borrow_mut().push(useless));
}

/// The worries of the unit that has just parsed, in source order. An `EVAL` in
/// the body of a class (not `takes_no_methods`) has none: the class takes them.
// Cost: O(n log n), n = declarations noted.
pub(super) fn take(takes_no_methods: bool) -> Vec<Worry> {
    let noted = NOTED.with(|noted| std::mem::take(&mut *noted.borrow_mut()));
    if noted.is_empty() {
        return Vec::new();
    }
    let file = super::stmt::simple::parser_source_file();
    let (mut own, others): (Vec<_>, Vec<_>) = noted.into_iter().partition(|u| u.file == file);
    // A unit parsed while another is under way leaves that one's notes alone.
    NOTED.with(|noted| *noted.borrow_mut() = others);
    if !takes_no_methods {
        return Vec::new();
    }
    own.sort_by_key(|useless| useless.at);
    own.dedup_by_key(|useless| useless.at);
    let mut worries = Vec::with_capacity(own.len());
    for useless in own {
        let (line, at) = (useless.line, useless.at);
        let message = useless.message();
        let accessor = useless.accessor && useless.place == "the mainline";
        worries.push(Worry {
            message,
            line,
            at,
            kind: Kind::Useless {
                name: useless.name,
                place: useless.place,
            },
        });
        if accessor {
            worries.push(Worry {
                message: "Useless generation of accessor method in mainline".to_string(),
                line,
                at,
                kind: Kind::Plain,
            });
        }
    }
    worries
}
