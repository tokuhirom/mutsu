use super::io_spec_kind::SpecKind;
use super::io_spec_lexical;
use super::io_spec_paths::process_cwd;
use super::*;
use crate::value::AttrMap;

impl Interpreter {
    /// Join a `child`/`add` name onto a path lexically (no filesystem access),
    /// honoring the receiver's SPEC (Win32 vs POSIX separators). Raises
    /// `X::IO::Null` for an embedded null byte. Shared by the `IO::Path` rows
    /// (`add`) and `io_path_child` so the join is implemented once.
    pub(crate) fn io_path_join_child(
        attributes: &AttrMap,
        p: &str,
        child_name: &str,
    ) -> Result<String, RuntimeError> {
        if child_name.contains('\0') || p.contains('\0') {
            return Err(crate::runtime::null_in_path());
        }
        let kind = Self::io_path_spec_kind(attributes);
        Ok(io_spec_lexical::join(kind, "", p, child_name))
    }

    pub(crate) fn clone_io_path_with_path(
        attributes: &AttrMap,
        class: Symbol,
        path: String,
    ) -> Value {
        let mut new_attrs = attributes.clone();
        new_attrs.insert("path".to_string(), Value::str(path));
        Value::make_instance(class, new_attrs)
    }

    /// The kind a class derived from an `IO::Spec` class inherits `method`
    /// from, when a row of that kind answers the method and the derived class
    /// does not (or hands the call on with `callsame`).
    // Cost: O(1) for a method no such row answers; O(m) else, m = MRO length.
    fn inherited_spec_kind(&mut self, target: &Value, method: Symbol) -> Option<SpecKind> {
        let class = match target.view() {
            ValueView::Package(name) => name,
            ValueView::Instance { class_name, .. } => class_name,
            _ => return None,
        };
        let declares = |owner: &&str| {
            crate::builtins::method_table::owner_declares_sym(Symbol::intern(owner), method)
        };
        if !SpecKind::CLASS_OWNERS.iter().any(declares) {
            return None;
        }
        let kind = self
            .types
            .class_mro(class.as_str())
            .iter()
            .find_map(|ancestor| SpecKind::of(&Value::package(*ancestor)))?;
        (!self.has_user_method_of(class, method)
            || self.dispatch.native_base_bypass_hit(target, method))
        .then_some(kind)
    }

    /// `method` of an `IO::Spec` class or of a class derived from one, when a
    /// row of the class answers it.
    // Cost: as `inherited_spec_kind`, plus the row.
    pub(crate) fn io_spec_class_row(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // The rows know the built-in classes alone.
        let (kind, class) = match SpecKind::of(target) {
            Some(kind) => (kind, target.clone()),
            None => {
                let kind = self.inherited_spec_kind(target, Symbol::intern(method))?;
                (kind, Value::package(Symbol::intern(kind.class_name())))
            }
        };
        crate::builtins::method_table::invoke_owner(self, kind.owners(), method, args, || class)
    }

    /// The rules the path follows: its `SPEC` attribute's, the platform's
    /// when it has none.
    // Cost: O(1).
    pub(crate) fn io_path_spec_kind(attributes: &AttrMap) -> SpecKind {
        SpecKind::of_attr(attributes.get("SPEC"))
    }

    /// The directory separator the path's SPEC writes.
    // Cost: O(1).
    pub(crate) fn io_path_sep(attributes: &AttrMap) -> char {
        match Self::io_path_spec_kind(attributes) {
            SpecKind::Win32 => '\\',
            _ => '/',
        }
    }

    /// What `IO::Path.ACCEPTS` compares: the path made absolute against its own
    /// `CWD`, under its own SPEC.
    // Cost: O(n), n = chars of the path and its `CWD`.
    pub(crate) fn io_path_accepts_key(attributes: &AttrMap) -> String {
        let attr = |name: &str| attributes.get(name).map(Value::to_string_value);
        let cwd = process_cwd();
        io_spec_lexical::rel2abs(
            Self::io_path_spec_kind(attributes),
            &attr("path").unwrap_or_default(),
            attr("cwd").as_deref().unwrap_or(&cwd),
            &cwd,
        )
    }

    /// `io_path_accepts_key` of the `IO::Path` a string on the other side makes.
    // Cost: O(n), n = chars of the path and the current directory.
    pub(crate) fn io_path_accepts_key_of_str(path: &str) -> String {
        let cwd = process_cwd();
        io_spec_lexical::rel2abs(SpecKind::platform(), path, &cwd, &cwd)
    }
}
