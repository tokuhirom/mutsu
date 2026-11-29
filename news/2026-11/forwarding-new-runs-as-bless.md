# A `new` that only forwards to `bless` runs as that call

`method new(*%_) { self.bless(|%_, :meta(%_)) }` is the commonest user
constructor. The user-`new` lane already replayed its dispatch, but every call
still pushed the method's frame, bound `%_`, slipped it back into Pairs, built
the extra named arguments and left through the method epilogue, around a
`bless` the bless lane then answered.

The user-`new` lane now recognizes, once per class, a body that is exactly
that closed op list (`GetLocal(self) GetHashVar(%_) MakeSlip`, then
`:key(%_)`/`:key(<literal>)` named arguments, then `CallMethodMut bless` on
`self` and `DerefContainer`, nothing else, no return type, the implicit
`*%_` only) and runs it as the `bless` call (`vm_user_new_forward.rs`): the
call's own Pairs (which `|%_` would have produced) followed by the extra
arguments go straight to the native `bless`, under the bless lane's memo and
guards. Anything outside the list, or a `bless` the lane does not hold, runs
the method's frame as before.

The lane's early form also asks its class-shape memo once instead of twice,
and the native default constructor passes its class symbol instead of
re-interning the class name.

bench-ctor's construction went from 149.6k to 123.0k instructions and from
118 to 86 allocations (#19399).
