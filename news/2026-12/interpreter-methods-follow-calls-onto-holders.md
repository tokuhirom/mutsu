# 508 more `Interpreter` methods live on the subsystem that owns their state

ADR-10779 D1 says each subsystem holder "receives the `Interpreter` methods that touch only its
own state, as its own methods". The first pass (December 17) moved the 311 methods that touch one
holder and call nothing else. This pass follows the calls: a method moves when everything it
reads is one holder's field and every `self.m()` it makes is itself a method that moves to the
same holder, computed as a fixpoint over all 9,492 `impl Interpreter` functions.

That moves 508 methods: 359 onto `TypeState`, 40 onto `LexicalState`, 33 onto `IoState`, 28 onto
`DispatchState`, 22 onto `ModuleState`, 8 each onto `ControlState` and `ThreadSharing`, 4 onto
`EvalState`, 3 onto `RegexGrammarState`, 2 onto `AsyncState` and 1 onto `ResolutionCaches`. Each
lands in an `impl` block of its holder in the file it already lived in, so `git blame` and the
file layout stay put; about 4,200 call sites now name the holder (`self.types.class_mro(..)`).
The eight output and exit methods the `mutsu` binary and the embedding API call stay on
`Interpreter` as one-line forwards.

Not moved: a method that also reads a frame field, touches two holders, passes `self` on, or is
named by path (`Interpreter::m` as a function pointer or a method-table macro argument). Those
stay on `Interpreter`, as D1 intends for methods that need more than one subsystem.
