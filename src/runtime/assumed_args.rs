//! The arguments a `.assuming`-made code object is called with.

use super::*;

/// Where an argument of the merged call comes from: its position in the
/// call as written, `None` for a primer.
type Origin = Option<usize>;

/// The place in the primed signature of the call's `positional`-th argument
/// (a signature index as [`rw_arg_container::split_positional`] reads it).
// Cost: O(p), p = primers.
pub(crate) fn place_after_primers(primers: &[Value], positional: usize) -> usize {
    let (index, _) = rw_arg_container::split_positional(positional);
    if index >= crate::opcode::RWARG_NAMED as usize
        || index == crate::opcode::RWARG_POSITIONAL_UNKNOWN as usize
    {
        return positional;
    }
    let mut open = 0;
    for (place, primer) in primers.iter().enumerate() {
        if super::assuming_surplus::is_assumed_placeholder(primer) {
            if open == index {
                return positional - index + place;
            }
            open += 1;
        }
    }
    positional - open + primers.len()
}

impl Interpreter {
    /// `args` with the primers of a `.assuming`-made code object merged in:
    /// each `*` primer takes the next positional argument, the other primers
    /// stand as given, the positionals left over follow them, and the named
    /// arguments are the assumed ones overridden by the call's. The one
    /// implementation every call path of such a code object uses. The pending
    /// argument sources follow their arguments, so an `is rw` parameter still
    /// finds the caller's variable.
    // Cost: O(a + p), a = arguments, p = primers.
    pub(crate) fn merge_assumed_args(
        &mut self,
        data: &crate::value::SubData,
        args: Vec<Value>,
    ) -> Vec<Value> {
        if data.assumed_positional.is_empty() && data.assumed_named.is_empty() {
            return args;
        }
        let mut named: crate::value::user_key_map::UserKeyMap<(Value, Origin)> = data
            .assumed_named
            .iter()
            .map(|(key, value)| (key.clone(), (value.clone(), None)))
            .collect();
        let mut incoming_positional = Vec::new();
        for (at, arg) in args.into_iter().enumerate() {
            if let ValueView::Pair(key, boxed) = arg.view() {
                named.insert(key.clone(), (boxed.clone(), Some(at)));
            } else {
                incoming_positional.push((arg, Some(at)));
            }
        }
        let mut incoming = incoming_positional.into_iter();
        let mut merged: Vec<(Value, Origin)> = Vec::new();
        for assumed in &data.assumed_positional {
            if super::assuming_surplus::is_assumed_placeholder(assumed) {
                merged.extend(incoming.next());
            } else {
                merged.push((assumed.clone(), None));
            }
        }
        merged.extend(incoming);
        merged.extend(
            named
                .into_iter()
                .map(|(key, (value, origin))| (Value::pair(key, value), origin)),
        );
        let (merged, origins): (Vec<Value>, Vec<Origin>) = merged.into_iter().unzip();
        self.dispatch.realign_call_arg_sources(&origins);
        merged
    }
}

impl crate::runtime::dispatch_state::DispatchState {
    /// Move the pending argument sources to the arguments' places in a merged
    /// argument list.
    // Cost: O(a * n), a = merged arguments, n = native arguments of the call.
    fn realign_call_arg_sources(&mut self, origins: &[Origin]) {
        let Some(sources) = self.pending_call_arg_sources_handle() else {
            return;
        };
        let names = origins
            .iter()
            .map(|origin| origin.and_then(|at| sources.get(at).cloned().flatten()))
            .collect();
        let natives = origins
            .iter()
            .zip(0u32..)
            .filter_map(|(origin, place)| Some((place, sources.native_type((*origin)?)?)))
            .collect();
        self.set_pending_call_arg_sources_shared(Some(std::sync::Arc::new(
            crate::opcode::ArgSourceNames::with_natives(names, natives),
        )));
    }
}
