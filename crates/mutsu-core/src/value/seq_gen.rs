//! The term generator of a `...` sequence, as data: how the next term is
//! derived from the previous ones (`SeqMode`), where the sequence ends
//! (`EndpointKind`), and the per-sequence facts derived once from its seeds.
//!
//! `Interpreter::eval_sequence` builds one and runs it for an eager prefix
//! (`Interpreter::run_seq_gen`). A finite sequence whose prefix ends before
//! its endpoint keeps the generator in its lazy list
//! (`ClosureSeqState::native`), so pulling past the prefix resumes the same
//! generation instead of the sequence being cut off at the prefix length.

use super::{SeqClosureCount, SeqGeneratorShape, Value};

/// How the next term of a sequence is computed.
#[derive(Clone, Debug)]
pub enum SeqMode {
    /// `last + step` (or `.succ`/`.pred` for a string or a non-numeric term).
    Arithmetic(f64),
    /// `last * ratio`, inexact.
    Geometric(f64),
    /// `last * num / den`, exact.
    GeometricRat(i64, i64),
    /// `last + step`, where a `Num` would lose a part of a term.
    ExactStep(Value),
    /// `last * ratio`, where a `Num` would lose a part of a term.
    ExactRatio(Value),
    /// `.succ` of an object that is `Less` than the endpoint object by `cmp`,
    /// `.pred` of one that is `More`, for as long as a term stays there.
    /// Without an endpoint the last two seeds were compared; `Equal` repeats
    /// the last one.
    Objects(std::cmp::Ordering),
    /// `.succ` of a lone Junction, until a term matches the endpoint value.
    Junction,
    /// A user generator closure.
    Closure,
    /// The seeds, whose last three follow no pattern: the first term after
    /// them is the error.
    Undeducible(Vec<Value>),
}

/// What ends a sequence.
#[derive(Clone, Debug)]
pub enum EndpointKind {
    /// A value (or a type object) the sequence stops at or passes.
    Value(Value),
    /// A predicate closure.
    Closure(Value),
    /// A regex pattern a term's string form matches.
    Regex(String),
}

/// Everything the generation step reads, fixed for the whole sequence.
#[derive(Clone, Debug)]
pub struct SeqGen {
    pub mode: SeqMode,
    pub endpoint_kind: Option<EndpointKind>,
    /// `...^`: the endpoint itself is not a term.
    pub exclusive: bool,
    /// The first seed: a geometric sequence's reachability test reads it.
    pub first_seed: Option<Value>,
    /// The terms are strings (`.succ`/`.pred` stepping).
    pub is_string_seq: bool,
    /// Single-character strings step by codepoint.
    pub use_codepoint: bool,
    /// The strings step by `.succ`/`.pred` as those methods define them: the
    /// sequence was written with two or more seeds, or has no endpoint.
    pub string_steps: bool,
    /// Zero-padded digit strings step in this radix.
    pub digit_string_radix: Option<u32>,
    /// Equal-width strings step through each character's range in product order.
    pub string_product: bool,
    /// An exact fractional arithmetic step.
    pub rat_step: Option<(i64, i64)>,
    /// The generator closure of a `SeqMode::Closure` sequence.
    pub generator: Option<Value>,
    pub generator_shape: SeqGeneratorShape,
    /// Raku's `.count` of a closure endpoint.
    pub endpoint_count: SeqClosureCount,
}

/// How a run of the generator ended.
#[derive(Clone, Copy, Debug, Default)]
pub struct SeqGenOutcome {
    /// The sequence ended (endpoint reached or passed, or the generator
    /// stopped) instead of the run reaching its term budget.
    pub ended: bool,
    /// A generator closure signalled the end (`last`).
    pub generation_finished: bool,
    /// A value endpoint was reached.
    pub endpoint_reached: bool,
    /// A generator of an endpoint-less sequence errored; the rest is deferred.
    pub deferred_after_generator_error: bool,
}
