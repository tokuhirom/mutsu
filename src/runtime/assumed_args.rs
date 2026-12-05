//! The arguments a `.assuming`-made code object is called with.

use super::*;

impl Interpreter {
    /// `args` with the primers of a `.assuming`-made code object merged in:
    /// each `*` primer takes the next positional argument, the other primers
    /// stand as given, the positionals left over follow them, and the named
    /// arguments are the assumed ones overridden by the call's. The one
    /// implementation every call path of such a code object uses.
    // Cost: O(a + p), a = arguments, p = primers.
    pub(crate) fn merge_assumed_args(data: &crate::value::SubData, args: Vec<Value>) -> Vec<Value> {
        if data.assumed_positional.is_empty() && data.assumed_named.is_empty() {
            return args;
        }
        let mut named = data.assumed_named.clone();
        let mut incoming_positional = Vec::new();
        for arg in args {
            if let ValueView::Pair(key, boxed) = arg.view() {
                named.insert(key.clone(), boxed.clone());
            } else {
                incoming_positional.push(arg);
            }
        }
        let mut incoming = incoming_positional.into_iter();
        let mut positional = Vec::new();
        for assumed in &data.assumed_positional {
            let is_placeholder = matches!(assumed.view(), ValueView::Whatever)
                || matches!(assumed.view(), ValueView::Num(f) if f.is_infinite())
                || matches!(assumed.view(), ValueView::Rat(_, 0));
            if is_placeholder {
                positional.extend(incoming.next());
            } else {
                positional.push(assumed.clone());
            }
        }
        positional.extend(incoming);
        for (key, value) in named {
            positional.push(Value::pair(key, value));
        }
        positional
    }
}
