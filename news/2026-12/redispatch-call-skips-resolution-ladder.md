# `callwith`/`callsame` calls skip the function resolution ladder

A call to `callsame`, `callwith`, `nextsame`, `nextwith` or `samewith` written
as a function always ends at the interpreter's re-dispatcher, unless a user
routine of that name shadows it. Even so, every call first walked the whole
resolution ladder of `dispatch_func_call_inner`: the compiled-function lookup,
the typed resolutions and `try_native_function`. That cost ~12k instructions
per call before the re-dispatch started.

When no routine of that name is declared, proto'd or multi'd (a lexical
`&callwith` is still checked first, as before), the call now goes straight to
the re-dispatcher, the way the compiler-internal subscript-adverb builtin
already did (`src/vm/vm_call_terminal_front.rs`).

On the release build (callgrind, per call): a `Proxy` subclass whose `new` is
`callwith(:$FETCH, :$STORE)` went from 95k to 84k instructions per `new`, and
AttrX::Mooish's `Lazy.new` from 921k to 905k (#15688).
