//! The tests of `mutsu_core::opcode::lexsub_free_slots` that run the interpreter, kept on this
//! side of the crate boundary (ADR-22524).

use crate::compiler::Compiler;
use crate::opcode::OpCode;

/// A `GetLexFree` slot is opened empty by every frame entry: it is a
/// fresh local, so no call seeds it from the env by its hidden name
/// (#8673).
#[test]
fn hidden_lex_free_slot_is_fresh() {
    let src = "use nqp;\nsub outer(\\obj) {\n    my str @out;\n    my $c = 1;\n    \
               sub inner(\\o --> Nil) { nqp::push_s(@out, o ~ $c) }\n    inner(obj);\n    @out\n}\n";
    let (stmts, _) = crate::parse_dispatch::parse_source(src).expect("source parses");
    let (_, fns) = Compiler::new().compile(&stmts);
    let slots: Vec<(bool, u32)> = fns
        .values()
        .flat_map(|cf| {
            cf.code.ops.iter().filter_map(|op| match op {
                OpCode::GetLexFree { slot, .. } => {
                    Some((cf.code.is_fresh_local(*slot as usize), *slot))
                }
                _ => None,
            })
        })
        .collect();
    assert!(
        !slots.is_empty(),
        "`inner` reads its free variables through GetLexFree"
    );
    assert!(
        slots.iter().all(|(fresh, _)| *fresh),
        "every GetLexFree slot is fresh: {slots:?}"
    );
}
