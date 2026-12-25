# A rare branch no longer keeps a whole loop from running natively

A loop over integers runs as native code when the compiler knows every
operation in it. One operation it does not know, such as `@found.push: ...` of
a list or a `say`, used to rule that out for the whole loop, even in a branch
taken once in a thousand iterations. Now the loop runs natively up to such a
branch, runs that one iteration on the general path and goes back to native
code. `nqp::getuniprop_int` and `nqp::getuniprop_bool` run natively too.

The scan for the code points of a Unicode property in #18034 goes from
@@BEFORE@@ s to @@AFTER@@ s (rakudo: @@RAKU@@ s).
