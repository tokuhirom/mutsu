//! An `IO::Path` whose `SPEC` is a user's class: its methods ask that class,
//! where the rows of a built-in `IO::Spec` class compute with the rules of the
//! class (#26227).

use super::io_spec_kind::SpecKind;
use super::*;
use crate::value::AttrMap;

/// Methods that read the path as it is written; every other one reaches the
/// file system at the absolute path the `SPEC` class makes.
const TEXT_METHODS: &[&str] = &[
    "ACCEPTS", "CWD", "Int", "Num", "Numeric", "Rat", "Real", "SPEC", "Str", "WHICH", "extension",
    "gist", "path", "pred", "succ",
];

// Cost: O(1).
fn spec_class(spec: &Value) -> Option<Symbol> {
    match spec.view() {
        ValueView::Package(name) => Some(name),
        ValueView::Instance { class_name, .. } => Some(class_name),
        _ => None,
    }
}

impl Interpreter {
    /// Whether `target` is an `IO::Path` that follows a class other than the
    /// built-in `IO::Spec` ones.
    // Cost: O(1).
    pub(crate) fn follows_user_spec(target: &Value) -> bool {
        match target.view() {
            ValueView::Instance { attributes, .. } => attributes
                .as_map()
                .get("SPEC")
                .is_some_and(|spec| spec_class(spec).is_some() && SpecKind::of(spec).is_none()),
            _ => false,
        }
    }

    /// The path a user's `SPEC` class makes of a `volume`, a `dirname` and a
    /// `basename`, `None` for a built-in class.
    // Cost: one call of the class's `join`.
    pub(crate) fn join_by_user_spec(
        &mut self,
        spec: Option<&Value>,
        parts: [&str; 3],
    ) -> Option<Result<String, RuntimeError>> {
        let spec = spec.filter(|spec| spec_class(spec).is_some() && SpecKind::of(spec).is_none())?;
        let args = parts.into_iter().map(Value::str_from).collect();
        let joined = self.call_method_with_values(spec.clone(), "join", args);
        Some(joined.map(|path| path.to_string_value()))
    }

    /// `target.method(|args)` of a path that [`Self::follows_user_spec`]: the class
    /// is asked as Rakudo's `IO::Path` asks it. `None` when the class derives
    /// from no built-in one.
    // Cost: O(p) plus the calls of the class's methods, p = chars of the path.
    pub(crate) fn io_path_through_spec(
        &mut self,
        target: &Value,
        method: &str,
        positional: &[Value],
        named: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        let attributes = AttrMap::clone(&attributes.as_map());
        let spec = attributes.get("SPEC")?.clone();
        let kind = self
            .types
            .class_mro(spec_class(&spec)?.as_str())
            .iter()
            .find_map(|ancestor| SpecKind::of(&Value::package(*ancestor)))?;
        let path = SpecPath {
            target,
            class: class_name,
            attributes,
            spec,
            kind,
        };
        Some(self.ask_path_spec(&path, method, positional, named))
    }

    // Cost: as `io_path_through_spec`.
    fn ask_path_spec(
        &mut self,
        path: &SpecPath<'_>,
        method: &str,
        positional: &[Value],
        named: &[Value],
    ) -> Result<Value, RuntimeError> {
        let text = path.text();
        match (method, positional) {
            ("IO", []) => Ok(path.target.clone()),
            ("absolute", []) => {
                let cwd = path.cwd();
                self.call_spec(path, "rel2abs", vec![text, cwd])
            }
            ("absolute", [base]) => {
                let absolute = self.call_spec(path, "is-absolute", vec![text.clone()])?;
                let base = if absolute.truthy() { path.cwd() } else { base.clone() };
                self.call_spec(path, "rel2abs", vec![text, base])
            }
            ("relative", [] | [_]) => {
                let absolute = self.ask_path_spec(path, "absolute", &[], &[])?;
                let base = match positional {
                    [base] => base.clone(),
                    _ => Value::str(
                        self.get_dynamic_string("$*CWD")
                            .unwrap_or_else(super::io_spec_paths::process_cwd),
                    ),
                };
                self.call_spec(path, "abs2rel", vec![absolute, base])
            }
            ("is-absolute" | "is-relative", []) => {
                let absolute = self.call_spec(path, "is-absolute", vec![text])?.truthy();
                Ok(Value::truth(absolute == (method == "is-absolute")))
            }
            ("parts", []) => self.call_spec(path, "split", vec![text]),
            ("volume" | "dirname" | "basename", []) => {
                let parts = self.call_spec(path, "split", vec![text])?;
                self.call_method_with_values(parts, method, Vec::new())
            }
            ("cleanup", []) => {
                let clean = self.call_spec(path, "canonpath", vec![text])?;
                Ok(path.with_text(clean))
            }
            ("sibling", [name]) => {
                let (volume, dirname, _) = self.spec_parts(path)?;
                let args = vec![volume, dirname, Value::str(name.to_string_value())];
                self.join_by_spec(path, args)
            }
            ("child", [name]) => {
                let name = Value::str(name.to_string_value());
                self.join_by_spec(path, vec![Value::str_from(""), text, name])
            }
            ("add", children) => {
                let mut flat = Vec::new();
                for child in children {
                    crate::builtins::flat_val(child, &mut flat, true);
                }
                let sep = self.call_spec(path, "dir-sep", Vec::new())?.to_string_value();
                let names: Vec<String> = flat.iter().map(Value::to_string_value).collect();
                let name = Value::str(names.join(&sep));
                self.join_by_spec(path, vec![Value::str_from(""), text, name])
            }
            ("parent", []) => self.parent_by_spec(path),
            ("parent", [levels]) if matches!(levels.view(), ValueView::Int(n) if n >= 0) => {
                let mut at = path.target.clone();
                for _ in 0..levels.to_bigint().try_into().unwrap_or(i64::MAX) {
                    let above = self.call_method_with_values(at.clone(), "parent", Vec::new())?;
                    // A root is its own parent.
                    if above.to_string_value() == at.to_string_value() {
                        break;
                    }
                    at = above;
                }
                Ok(at)
            }
            ("raku" | "perl", _) => Ok(Value::str(
                self.io_path_raku(path.class.as_str(), &path.attributes),
            )),
            _ if TEXT_METHODS.contains(&method) => {
                self.call_by_rules(path, None, method, positional, named)
            }
            _ => {
                let absolute = self.ask_path_spec(path, "absolute", &[], &[])?;
                let usual = super::io_spec_lexical::rel2abs(
                    path.kind,
                    &text.to_string_value(),
                    &path.cwd().to_string_value(),
                    &super::io_spec_paths::process_cwd(),
                );
                let at = (absolute.to_string_value() != usual).then_some(absolute);
                self.call_by_rules(path, at, method, positional, named)
            }
        }
    }

    /// `method` of the same path under the built-in class the user's derives
    /// from, at the path `at` when given. A path it answers follows the user's
    /// class again.
    // Cost: O(a) plus the method, a = attributes of the path.
    fn call_by_rules(
        &mut self,
        path: &SpecPath<'_>,
        at: Option<Value>,
        method: &str,
        positional: &[Value],
        named: &[Value],
    ) -> Result<Value, RuntimeError> {
        let mut attributes = path.attributes.clone();
        let rules = Value::package(Symbol::intern(path.kind.class_name()));
        attributes.insert("SPEC".to_string(), rules.clone());
        if let Some(at) = &at {
            attributes.insert("path".to_string(), at.clone());
        }
        let plain = Value::make_instance(path.class, attributes);
        let args = positional.iter().chain(named).cloned().collect();
        let answer = self.call_method_with_values(plain, method, args)?;
        if method == "SPEC" {
            return Ok(path.spec.clone());
        }
        // The entries of a directory follow the class too.
        if method == "dir" && !Self::is_io_path_value(&answer) {
            let entries = crate::runtime::value_to_list(&answer)
                .into_iter()
                .map(|entry| path.follow(entry, &rules, at.as_ref()))
                .collect();
            return Ok(Value::seq(entries));
        }
        Ok(path.follow(answer, &rules, at.as_ref()))
    }

    // Cost: one call of the class's method.
    fn call_spec(
        &mut self,
        path: &SpecPath<'_>,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.call_method_with_values(path.spec.clone(), method, args)
    }

    // Cost: one call of the class's `join`.
    fn join_by_spec(
        &mut self,
        path: &SpecPath<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let joined = self.call_spec(path, "join", args)?;
        Ok(path.with_text(joined))
    }

    /// The volume, the directory and the basename the class's `split` answers.
    // Cost: one call of the class's `split`.
    fn spec_parts(&mut self, path: &SpecPath<'_>) -> Result<(Value, Value, Value), RuntimeError> {
        let parts = self.call_spec(path, "split", vec![path.text()])?;
        Ok((
            self.call_method_with_values(parts.clone(), "volume", Vec::new())?,
            self.call_method_with_values(parts.clone(), "dirname", Vec::new())?,
            self.call_method_with_values(parts, "basename", Vec::new())?,
        ))
    }

    /// `IO::Path.parent`, by the class's own methods.
    // Cost: O(d) plus those calls, d = segments of the directory.
    fn parent_by_spec(&mut self, path: &SpecPath<'_>) -> Result<Value, RuntimeError> {
        let (volume, dirname, basename) = self.spec_parts(path)?;
        let absolute = self.call_spec(path, "is-absolute", vec![path.text()])?;
        let empty = Value::str_from("");
        if absolute.truthy() {
            return self.join_by_spec(path, vec![volume, dirname, empty]);
        }
        let curdir = self.call_spec(path, "curdir", Vec::new())?;
        let updir = self.call_spec(path, "updir", Vec::new())?;
        let same = |a: &Value, b: &Value| a.to_string_value() == b.to_string_value();
        if same(&dirname, &curdir) && same(&basename, &curdir) {
            return self.join_by_spec(path, vec![volume, curdir, updir]);
        }
        if same(&basename, &updir) {
            let only_updirs = same(&dirname, &curdir) || {
                let segments = self.call_spec(path, "splitdir", vec![dirname.clone()])?;
                crate::runtime::value_to_list(&segments)
                    .iter()
                    .all(|segment| same(segment, &updir))
            };
            if only_updirs {
                let up = self.call_spec(path, "catdir", vec![dirname, updir.clone()])?;
                return self.join_by_spec(path, vec![volume, up, updir]);
            }
        }
        self.join_by_spec(path, vec![volume, dirname, empty])
    }
}

/// A path that follows a user's class.
struct SpecPath<'a> {
    target: &'a Value,
    class: Symbol,
    attributes: AttrMap,
    spec: Value,
    /// The built-in class the user's derives from.
    kind: SpecKind,
}

impl SpecPath<'_> {
    // Cost: O(p), p = chars of the path.
    fn text(&self) -> Value {
        Value::str(
            self.attributes
                .get("path")
                .map(Value::to_string_value)
                .unwrap_or_default(),
        )
    }

    /// The directory the path is relative to.
    // Cost: O(c), c = chars of the directory.
    fn cwd(&self) -> Value {
        Value::str(
            self.attributes
                .get("cwd")
                .map(Value::to_string_value)
                .unwrap_or_else(super::io_spec_paths::process_cwd),
        )
    }

    /// `answer`, when it is a path that follows `rules`, as one that follows
    /// the user's class; the path `at` is the one the user wrote.
    // Cost: O(a), a = attributes of the path.
    fn follow(&self, answer: Value, rules: &Value, at: Option<&Value>) -> Value {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = answer.view()
        else {
            return answer;
        };
        let mut attributes = AttrMap::clone(&attributes.as_map());
        if !Interpreter::is_io_path_value(&answer) || attributes.get("SPEC") != Some(rules) {
            return answer;
        }
        attributes.insert("SPEC".to_string(), self.spec.clone());
        if at.is_some() && attributes.get("path") == at {
            attributes.insert("path".to_string(), self.text());
        }
        Value::make_instance(class_name, attributes)
    }

    // Cost: O(a + p), a = attributes of the path, p = chars of `text`.
    fn with_text(&self, text: Value) -> Value {
        Interpreter::clone_io_path_with_path(&self.attributes, self.class, text.to_string_value())
    }
}
