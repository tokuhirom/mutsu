//! The default `ARGS-TO-CAPTURE`: how a command line becomes the arguments
//! of `MAIN`.
//!
//! A port of Rakudo's `default-args-to-capture` (`src/core.c/Main.rakumod`).
//! The command line is read once, against every candidate together; which
//! candidate takes the result is decided afterwards by its signature
//! ([`super::main_args`]).

use super::*;
use crate::ast::{FunctionDef, ParamDef};
use crate::value::ValueMap;
use std::collections::HashSet;

/// What the command line says, as the arguments of a call.
#[derive(Clone, Default)]
pub(super) struct ParsedMainArgs {
    pub(super) positional: Vec<Value>,
    /// In the order their names first appear; each name once.
    pub(super) named: Vec<(String, Value)>,
}

impl ParsedMainArgs {
    /// `Hash.push` of `name => value`: a repeated name collects its values
    /// into an Array.
    // Cost: O(n) in the names seen so far.
    fn push_named(&mut self, name: &str, value: Value) {
        let Some((_, seen)) = self.named.iter_mut().find(|(n, _)| n == name) else {
            self.named.push((name.to_string(), value));
            return;
        };
        let mut items = match seen.view() {
            ValueView::Array(items, _) => items.as_slice().to_vec(),
            _ => vec![seen.clone()],
        };
        items.push(value);
        *seen = Value::real_array(items);
    }

    /// The arguments as a call passes them. The named values come out of a
    /// hash, so each is in a container (`:foo(Bool::True)`, `$[1, 2]`).
    pub(super) fn call_args(&self) -> Vec<Value> {
        let named = self
            .named
            .iter()
            .map(|(k, v)| Value::pair(k.clone(), v.clone().itemize_for_hash_element()));
        self.positional.iter().cloned().chain(named).collect()
    }

    /// The arguments as the `Capture` an `ARGS-TO-CAPTURE` returns.
    pub(super) fn to_capture(&self) -> Value {
        let named: ValueMap = self
            .named
            .iter()
            .map(|(k, v)| (k.clone(), v.clone().itemize_for_hash_element()))
            .collect();
        Value::capture(self.positional.clone(), named)
    }

    /// Whether help was asked for (a true `--help`).
    pub(super) fn wants_help(&self) -> bool {
        self.named.iter().any(|(k, v)| k == "help" && v.truthy())
    }
}

/// `%*SUB-MAIN-OPTS`.
#[derive(Default)]
pub(super) struct SubMainOpts {
    pub(super) named_anywhere: bool,
    bundling: bool,
    allow_no: bool,
    coerce_allomorphs_to: Option<String>,
    numeric_suffix_as_value: bool,
}

impl SubMainOpts {
    /// Respell the arguments the way `:allow-no` (`--no-x` is `--/x`) and
    /// `:numeric-suffix-as-value` (`-j42` is `--j=42`) ask for. `None` when
    /// neither changes anything.
    // Cost: O(total length of the arguments).
    pub(super) fn respell(&self, args: &[String]) -> Option<Vec<String>> {
        if !self.allow_no && !self.numeric_suffix_as_value {
            return None;
        }
        let respelled: Vec<String> = args
            .iter()
            .map(|arg| {
                if self.allow_no
                    && let Some(name) = arg.strip_prefix("--no-")
                {
                    return format!("--/{name}");
                }
                if self.numeric_suffix_as_value
                    && let Some((name, digits)) = split_numeric_suffix(arg)
                {
                    return format!("--{name}={digits}");
                }
                arg.clone()
            })
            .collect();
        (respelled != args).then_some(respelled)
    }
}

/// `-j42` as `('j', "42")`: one dash, one letter, then only digits.
fn split_numeric_suffix(arg: &str) -> Option<(char, &str)> {
    let mut chars = arg.strip_prefix('-')?.chars();
    let name = chars.next().filter(|c| c.is_alphabetic() || *c == '_')?;
    let digits = chars.as_str();
    (!digits.is_empty() && digits.chars().all(char::is_numeric)).then_some((name, digits))
}

/// One command-line word that names an option.
struct OptionWord<'a> {
    name: &'a str,
    /// What follows the first `=`.
    value: Option<&'a str>,
    negated: bool,
    /// Written with one dash (or a colon) rather than two.
    short: bool,
}

impl<'a> OptionWord<'a> {
    /// `word` as an option, or `None` for a positional argument. `-` alone
    /// is a positional.
    fn parse(word: &'a str) -> Option<Self> {
        let (rest, short) = if let Some(rest) = word.strip_prefix("--") {
            (rest, false)
        } else if word == "-" {
            return None;
        } else {
            (word.strip_prefix(['-', ':'])?, true)
        };
        let (rest, negated) = match rest.strip_prefix('/') {
            Some(rest) => (rest, true),
            None => (rest, false),
        };
        let (name, value) = match rest.split_once('=') {
            Some((name, value)) => (name, Some(value)),
            None => (rest, None),
        };
        Some(Self {
            name,
            value,
            negated,
            short,
        })
    }
}

impl Interpreter {
    pub(super) fn read_sub_main_opts(&self) -> SubMainOpts {
        let mut opts = SubMainOpts::default();
        let Some(hash) = self.env.get("%*SUB-MAIN-OPTS") else {
            return opts;
        };
        let ValueView::Hash(items) = hash.view() else {
            return opts;
        };
        for (key, value) in items.iter() {
            match key.as_str() {
                "named-anywhere" => opts.named_anywhere = value.truthy(),
                "bundling" => opts.bundling = value.truthy(),
                "allow-no" => opts.allow_no = value.truthy(),
                "coerce-allomorphs-to" => {
                    let name = match value.view() {
                        ValueView::Package(n) => n.resolve().to_string(),
                        _ => value.to_string_value(),
                    };
                    opts.coerce_allomorphs_to = Some(name);
                }
                "numeric-suffix-as-value" => opts.numeric_suffix_as_value = value.truthy(),
                _ => {}
            }
        }
        opts
    }

    /// The arguments `args` give a routine with these `candidates`.
    // Cost: O(a * n + p), a = arguments, n = distinct option names, p = the
    // parameters of all candidates.
    pub(super) fn default_args_to_capture(
        &mut self,
        args: &[String],
        candidates: &[FunctionDef],
    ) -> Result<ParsedMainArgs, RuntimeError> {
        let opts = self.read_sub_main_opts();
        if let Some(target) = &opts.coerce_allomorphs_to
            && !matches!(
                target.as_str(),
                "Numeric" | "Int" | "Rat" | "Num" | "Complex" | "Str"
            )
        {
            return Err(RuntimeError::new(format!(
                "Unsupported allomorph coercion: {target}"
            )));
        }
        let requires_value = self.options_requiring_value(candidates);
        let mut parsed = ParsedMainArgs::default();
        let mut rest = args.iter();
        while let Some(word) = rest.next() {
            // The first `--` makes everything after it positional.
            if word == "--" {
                for word in rest {
                    parsed.positional.push(self.main_arg_value(word, candidates, &opts)?);
                }
                break;
            }
            // So does the first positional, which may be followed by a `--`
            // that is then an argument like any other.
            let options_over = !opts.named_anywhere && !parsed.positional.is_empty();
            let option = if options_over { None } else { OptionWord::parse(word) };
            let Some(option) = option else {
                parsed.positional.push(self.main_arg_value(word, candidates, &opts)?);
                if options_over {
                    for word in rest {
                        parsed.positional.push(self.main_arg_value(word, candidates, &opts)?);
                    }
                    break;
                }
                continue;
            };
            if opts.bundling && option.short && option.name.chars().nth(1).is_some() {
                if option.negated {
                    return Err(RuntimeError::new(
                        "Can't combine bundling with explicit negation",
                    ));
                }
                if option.value.is_some() {
                    return Err(RuntimeError::new(
                        "Can't combine bundling with explicit arguments",
                    ));
                }
                for letter in option.name.chars() {
                    parsed.push_named(letter.encode_utf8(&mut [0; 4]), Value::TRUE);
                }
                continue;
            }
            // An option that needs a value takes the next word when it has
            // none (or an empty one) of its own.
            let text = if requires_value.contains(option.name) {
                match option.value {
                    Some(value) if !value.is_empty() => Some(value),
                    _ => Some(rest.next().map_or("", String::as_str)),
                }
            } else {
                option.value
            };
            let value = match text {
                None => Value::truth(!option.negated),
                Some(text) => {
                    let value = self.main_arg_value(text, candidates, &opts)?;
                    // rakudo mixes `False` into the text before `val` reads it, so
                    // a number is a new, plain allomorph.
                    if option.negated && matches!(value.view(), ValueView::Str(_)) {
                        Self::apply_but_mixin(value, Value::FALSE)?
                    } else {
                        value
                    }
                }
            };
            parsed.push_named(option.name, value);
        }
        Ok(parsed)
    }

    /// The names of the options that some candidate cannot bind to `True`,
    /// so that `--name` alone is not a flag there.
    // Cost: O(p), p = the parameters of all candidates.
    fn options_requiring_value(&mut self, candidates: &[FunctionDef]) -> HashSet<String> {
        let mut names = HashSet::new();
        for pd in candidates.iter().flat_map(|c| c.param_defs.iter()) {
            if pd.named && !pd.slurpy && !self.option_accepts_true(pd) {
                names.extend(param_all_names(pd));
            }
        }
        names
    }

    /// The value of one argument: the enum value it names, the allomorph
    /// `val` makes of a number, or the string itself.
    fn main_arg_value(
        &mut self,
        text: &str,
        candidates: &[FunctionDef],
        opts: &SubMainOpts,
    ) -> Result<Value, RuntimeError> {
        if let Some(value) = self.enum_value_named(text, candidates) {
            return Ok(value);
        }
        let value =
            crate::runtime::builtins_collection::builtin_val(&[Value::str(text.to_string())]);
        match &opts.coerce_allomorphs_to {
            Some(target) if !matches!(value.view(), ValueView::Str(_)) => {
                self.call_method_with_values(value, target, vec![])
            }
            _ => Ok(value),
        }
    }

    /// The enum value `text` names: one of a visible enum by its short or
    /// qualified name, or one of an enum a candidate's signature mentions,
    /// which need not be visible here.
    // Cost: O(e + p), e = the values of all enums, p = the parameters, plus one
    // `::(...)` lookup for a word that is some enum's value.
    fn enum_value_named(&self, text: &str, candidates: &[FunctionDef]) -> Option<Value> {
        match text {
            "True" | "Bool::True" => return Some(Value::TRUE),
            "False" | "Bool::False" => return Some(Value::FALSE),
            _ => {}
        }
        let value_of = |key: &str, name: &str| {
            let registry = self.types.registry();
            let variants = registry.enum_types.get(key)?;
            crate::runtime::builtins::enum_variant_by_name(key, variants, name)
        };
        if let Some((head, name)) = crate::qualified::split_qualified(Symbol::intern(text)) {
            return value_of(&self.resolve_enum_type_key(&head.resolve())?, &name.resolve());
        }
        let in_signature = candidates
            .iter()
            .flat_map(|c| c.param_defs.iter())
            .filter_map(|pd| pd.type_constraint.as_deref())
            .filter_map(|tc| self.resolve_enum_type_key(tc))
            .find_map(|key| value_of(&key, text));
        if in_signature.is_some() {
            return in_signature;
        }
        let known = self
            .types
            .registry()
            .enum_types
            .values()
            .any(|variants| variants.iter().any(|(k, _)| k == text));
        if !known {
            return None;
        }
        // The name has to be one the program can write: a module's unexported
        // `enum X::Part (second => ...)` leaves the word `second` alone.
        let value = self.resolve_indirect_type_name(text);
        matches!(value.view(), ValueView::Enum { .. }).then_some(value)
    }
}

/// Every name the named parameter `pd` answers to: a named alias chain
/// (`:x(:y(:$zed))`) answers to every link.
pub(super) fn param_all_names(pd: &ParamDef) -> Vec<String> {
    let sig = crate::value::signature::param_def_to_sig_param(pd, crate::value::signature::SigHome::Routine);
    if !sig.named_names.is_empty() {
        return sig.named_names;
    }
    vec![pd.name.trim_start_matches(['$', '@', '%', '&']).to_string()]
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parts(word: &str) -> Option<(&str, Option<&str>, bool, bool)> {
        OptionWord::parse(word).map(|o| (o.name, o.value, o.negated, o.short))
    }

    #[test]
    fn option_words() {
        assert_eq!(parts("--name"), Some(("name", None, false, false)));
        assert_eq!(parts("--/name"), Some(("name", None, true, false)));
        assert_eq!(parts("--n=a=b"), Some(("n", Some("a=b"), false, false)));
        assert_eq!(parts("--n="), Some(("n", Some(""), false, false)));
        assert_eq!(parts("-é=1"), Some(("é", Some("1"), false, true)));
        assert_eq!(parts(":/x"), Some(("x", None, true, true)));
        assert_eq!(parts("-"), None);
        assert_eq!(parts("name"), None);
        assert_eq!(parts(""), None);
    }

    #[test]
    fn respelled_words() {
        let opts = SubMainOpts {
            allow_no: true,
            numeric_suffix_as_value: true,
            ..Default::default()
        };
        let args: Vec<String> = ["--no-x", "-j42", "-é7", "-ab3", "x"]
            .map(String::from)
            .to_vec();
        assert_eq!(
            opts.respell(&args).unwrap(),
            ["--/x", "--j=42", "--é=7", "-ab3", "x"]
        );
        assert_eq!(opts.respell(&args[3..]), None);
    }
}
