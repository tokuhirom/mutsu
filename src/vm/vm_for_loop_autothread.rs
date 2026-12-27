//! `for any(1, 2), 3 -> Int $a, Int $b { }`: a turn whose parameter takes no
//! Junction runs once for each eigenstate, and answers one Junction of what
//! the turns answered.

use crate::opcode::ForLoopSpec;
use crate::value::{JunctionKind, Value, ValueView};

/// What became of one turn of a loop.
pub(super) enum Turn {
    /// It runs as it is.
    Plain,
    /// It runs once for each eigenstate of a Junction of this kind.
    Threaded(JunctionKind, Vec<Turn>),
}

/// The items of a loop with the Junctions its parameters do not take spread
/// out, and what became of each turn: `None` when no turn is threaded.
// Cost: O(n + t), n = items, t = items of the threaded turns.
pub(super) fn thread_turns(
    items: Vec<Value>,
    spec: &ForLoopSpec,
) -> (Vec<Value>, Option<Vec<Turn>>) {
    let arity = if spec.chunks_items() {
        spec.arity.max(1) as usize
    } else {
        1
    };
    let threads = |at: usize, item: &Value| {
        spec.autothreads(at % arity) && matches!(item.view(), ValueView::Junction { .. })
    };
    if !items.iter().enumerate().any(|(at, item)| threads(at, item)) {
        return (items, None);
    }
    let mut spread = Vec::with_capacity(items.len() * 2);
    let turns = items
        .chunks(arity)
        .map(|turn| thread_turn(turn, spec, &mut spread))
        .collect();
    (spread, Some(turns))
}

/// Push the items of the turns that `turn` runs as to `spread`. An `all` or
/// `none` Junction is threaded before an `any` or `one`, as in a call.
// Cost: O(e * a), e = combinations of eigenstates, a = items of the turn.
fn thread_turn(turn: &[Value], spec: &ForLoopSpec, spread: &mut Vec<Value>) -> Turn {
    let junctions = || {
        turn.iter()
            .enumerate()
            .filter_map(|(at, item)| match item.view() {
                ValueView::Junction { kind, values } if spec.autothreads(at) => {
                    Some((at, kind.clone(), values.clone()))
                }
                _ => None,
            })
    };
    let first = junctions()
        .find(|(_, kind, _)| matches!(kind, JunctionKind::All | JunctionKind::None))
        .or_else(|| junctions().next());
    let Some((at, kind, eigenstates)) = first else {
        spread.extend_from_slice(turn);
        return Turn::Plain;
    };
    let mut one = turn.to_vec();
    let turns = eigenstates
        .iter()
        .map(|state| {
            one[at] = state.clone();
            thread_turn(&one, spec, spread)
        })
        .collect();
    Turn::Threaded(kind, turns)
}

/// The answers of a loop, one for each turn as written. The answers of the
/// turns that ran stay as they are when a turn answered none or several.
// Cost: O(n), n = answers.
pub(super) fn gather_answers(answers: Vec<Value>, turns: &[Turn]) -> Vec<Value> {
    fn runs(turn: &Turn) -> usize {
        match turn {
            Turn::Plain => 1,
            Turn::Threaded(_, turns) => turns.iter().map(runs).sum(),
        }
    }
    fn answer(turn: &Turn, answers: &mut impl Iterator<Item = Value>) -> Option<Value> {
        match turn {
            Turn::Plain => answers.next(),
            Turn::Threaded(kind, turns) => {
                let states = turns
                    .iter()
                    .map(|turn| answer(turn, answers))
                    .collect::<Option<_>>()?;
                Some(Value::junction(kind.clone(), states))
            }
        }
    }
    if turns.iter().map(runs).sum::<usize>() != answers.len() {
        return answers;
    }
    let mut answers = answers.into_iter();
    turns
        .iter()
        .filter_map(|turn| answer(turn, &mut answers))
        .collect()
}
