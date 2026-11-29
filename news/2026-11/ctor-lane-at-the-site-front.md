# `Class.new(...)` is answered at the front of the method-call site

A construction the ctor lane has proven (`Class.new(named...)` reaching the
native default constructor) was answered by `try_ctor_early_lane`, inside
`exec_call_method_mut_named_op`. Before getting there, every such call walked
the `CallMethodMut` site's own layers -- the `.VAR` check, the method-table and
iterator lanes, `call_method_mut_site_around`'s receiver-writeback bookkeeping
(an env lookup of the receiver's name before and after, the attribute-container
prologue and epilogue) -- and the named op's receiver lanes, all of which
decline a type-object receiver calling `new`.

`vm_ctor_site_front` calls the same early lane from the site's front for a
type-object receiver, keeping what the site does for every call (source line,
`use fatal` explosion of a `Failure` argument, resume point, the method-call
scope, the post-call drains). A miss leaves the stack untouched.

`Dog.new(name => "Rex", legs => 4, breed => "Labrador")` in a loop: 13,932 →
11,088 instructions; `benchmarks/bench-class.raku` 1,029.1M → 953.1M (-7.4%;
profiling build, callgrind, same main).
