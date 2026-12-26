//! The path arguments of the file functions (`open`, `spurt`, `unlink`, ...)
//! that are no path yet: a type object, or an object of a user class. Each is
//! what its `.IO` answers, as rakudo's `IO()` parameters are; one without a
//! path is refused instead of naming a file `(Any)`.
use super::*;
use crate::value::ValueView;

/// The file functions that call `.IO` on each path themselves.
const EACH_PATH: &[&str] = &["unlink", "rmdir", "chmod"];

/// The file functions whose second path is a destination.
const TWO_PATHS: &[&str] = &["copy", "rename", "move", "link", "symlink"];

/// The name [`Interpreter::coerced_path_arguments`] takes for the destination
/// of an `IO::Path` method such as `.copy`.
pub(crate) const DESTINATION: &str = "destination";

/// The built-in classes whose instances the file functions read as a path.
const PATH_LIKE: &[&str] = &[
    "IO",
    "IO::Path",
    "IO::Handle",
    "IO::Special",
    "Dateish",
    "Distribution::Resource",
    "Exception",
    "Failure",
    "Junction",
];

impl Interpreter {
    /// `args` of the file function `name` with each path that is a type object
    /// or an object of a user class replaced by its `.IO`; `None` when there is
    /// none. A path that has no `.IO`, or whose `.IO` is a type object, is
    /// refused.
    // Cost: O(a), a = arguments and the elements of a list of paths, plus the
    // `.IO` calls.
    pub(crate) fn coerced_path_arguments(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        let Some((skipped, paths)) = io_env::path_argument_range(name) else {
            return Ok(None);
        };
        let positions: Vec<usize> = (0..args.len())
            .filter(|at| !args[*at].is_string_pair_value())
            .skip(skipped)
            .take(paths)
            .collect();
        let mut coerced: Option<Vec<Value>> = None;
        for (nth, at) in positions.into_iter().enumerate() {
            // The second path of `copy` and its like is where the first goes.
            let name = if nth > 0 && TWO_PATHS.contains(&name) { DESTINATION } else { name };
            let path = match args[at].as_list_items() {
                Some(items) if paths == usize::MAX => {
                    if !items.iter().any(|item| self.is_unread_path(item)) {
                        continue;
                    }
                    let mut read = Vec::with_capacity(items.len());
                    for item in items.iter() {
                        read.push(self.read_path(name, item, args)?);
                    }
                    Value::array(read)
                }
                _ if self.is_unread_path(&args[at]) => self.read_path(name, &args[at], args)?,
                _ => continue,
            };
            coerced.get_or_insert_with(|| args.to_vec())[at] = path;
        }
        Ok(coerced)
    }

    /// Whether `value` is a path only through its `.IO`: a type object or an
    /// object of a class that is none of the built-in path types.
    // Cost: O(m), m = classes in the MRO of an object, else O(1).
    fn is_unread_path(&self, value: &Value) -> bool {
        value.with_deref(|value| match value.view() {
            ValueView::Nil | ValueView::Package(_) => true,
            ValueView::Instance { class_name, .. } => {
                self.types
                    .registry()
                    .class_mro_readonly(class_name.as_str())
                    .is_some_and(|mro| !mro.iter().any(|c| PATH_LIKE.contains(&c.as_str())))
            }
            _ => false,
        })
    }

    /// The path `value` is for the file function `name` called with `args`.
    // Cost: the `.IO` call.
    fn read_path(
        &mut self,
        name: &str,
        value: &Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if !self.is_unread_path(value) {
            return Ok(value.clone());
        }
        let value = value.deref_container();
        if matches!(value.view(), ValueView::Package(ty) if ty == crate::sym!("Mu"))
            && !EACH_PATH.contains(&name)
        {
            return Err(Self::core_sub_no_match(name, args));
        }
        let path = match self.call_method_with_values(value.clone(), "IO", Vec::new()) {
            Ok(path) => path,
            Err(err) if !EACH_PATH.contains(&name) && methods_call_dispatch::is_method_not_found_for(&err, "IO") => {
                return Err(impossible_path(&value));
            }
            Err(err) => return Err(err),
        };
        if !matches!(path.view(), ValueView::Nil | ValueView::Package(_)) {
            return Ok(path);
        }
        // The method of the type object refuses the call in its own words.
        let (method, rest) = match name {
            "open" | "indir" => ("d", Vec::new()),
            DESTINATION => ("absolute", Vec::new()),
            "chmod" => (name, args.first().cloned().into_iter().collect()),
            "unlink" | "rmdir" => (name, Vec::new()),
            _ => (name, args.iter().skip(1).cloned().collect()),
        };
        if matches!(method, "slurp" | "spurt" | "absolute") {
            let rest = handed_on_arguments(method, rest);
            return Err(methods_signature_errors::builtin_type_no_match(
                "IO::Path", false, method, &rest,
            ));
        }
        let path_type = Value::package(crate::sym!("IO::Path"));
        self.call_method_with_values(path_type, method, rest)?;
        Err(impossible_path(&value))
    }
}

/// The arguments the function `method` calls the method of its name with:
/// rakudo's `slurp` and `spurt` of a text hand on an `:enc` of their own.
// Cost: O(a), a = arguments.
fn handed_on_arguments(method: &str, mut rest: Vec<Value>) -> Vec<Value> {
    let named = |rest: &[Value], name: &str| {
        rest.iter()
            .any(|arg| matches!(arg.view(), ValueView::Pair(key, _) if key == name))
    };
    let is_text = matches!(rest.first().map(Value::view), Some(ValueView::Str(_)));
    if named(&rest, "enc") || !(method == "slurp" && !named(&rest, "bin") || is_text) {
        return rest;
    }
    let plain = method == "spurt" && rest.len() == 1;
    let enc = if plain { Value::str("utf8".to_string()) } else { Value::package(crate::symbol::wk::any()) };
    rest.insert(usize::from(is_text), Value::pair("enc".to_string(), enc));
    rest
}

/// `X::Coerce::Impossible` of a `value` that has no `.IO`.
// Cost: O(1) plus the message's length.
fn impossible_path(value: &Value) -> RuntimeError {
    let source = match value.view() {
        ValueView::Package(name) => name.resolve(),
        _ => utils::got_type_name(value).to_string(),
    };
    let message = format!(
        "Impossible coercion from '{}' into 'IO': no acceptable coercion method found",
        crate::value::user_facing_type_name(&source)
    );
    RuntimeError::typed(
        "X::Coerce::Impossible",
        crate::value::ValueMap::from_iter([
            ("target-type".to_string(), Value::package(crate::sym!("IO"))),
            (
                "from-type".to_string(),
                Value::package(crate::symbol::Symbol::intern(&source)),
            ),
            (
                "hint".to_string(),
                Value::str("no acceptable coercion method found".to_string()),
            ),
            ("message".to_string(), Value::str(message)),
        ]),
    )
}
