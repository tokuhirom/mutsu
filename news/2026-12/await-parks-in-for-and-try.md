# An `await` inside a `for` loop or a `try` parks too (ADR-19820 stage 2)

Stage 1 of ADR-17790 let a `start` body give up its worker at an unresolved
`await`, but only at the body's top level. An `await` inside a loop or a `try`
still blocked its thread.

Now it parks there too, when every construct between the `await` and the body
can resume exactly. Those constructs are a `for` over a list or an integer
range (nested ones included), and a `try` region. Parking reuses the resume
records a lazy `gather` already suspends with (ADR-19820 §2, as the maintainer
decided). Three changes make them exact for an `await`:

- **Re-run, not skip.** On resume a record re-enters at the `await` op itself,
  where a `take` continues after itself.
- **Operand stack.** Each construct saves its part of the operand stack, so an
  `await` in the middle of an expression (`$s += 10 * await $p`) resumes with
  its operands in place.
- **No CATCH sees the park.** The park signal is a suspension, not an
  exception. ADR-0072's inline CATCH dispatch, which runs at the raise site,
  now passes it by (`is_inline_catchable`).

**When it parks.** The await's own call site decides. It parks only if it is in
the task root's code and call frame, and only if every nested interpreter range
it runs in belongs to a resume-capable construct. A new count of entered ranges
against resume-capable ones (`TaskPark::ranges` / `capable`) answers that. Any
other `await` keeps blocking: one in `while`/`loop`, a `given`, a bare block, a
CATCH handler or a called routine. Inside a parkable task root's own frame,
loop bodies stay out of the JIT, so every such `await` runs in the interpreter.

300 tasks parked in a `for` loop's `try` now hold fewer than 64 threads. Before,
they held 303.
