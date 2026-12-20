# Loops holding `my \x = ...` or `constant` run through the JIT

The JIT did not list the marker that a sigilless declaration (`my \y = $i`) and a `constant`
emit before their store. A loop body holding either one was rejected as a whole and ran on the
interpreter. The marker only sets one flag and steps, so it is now on the JIT's list and such
loops compile like any other (#22399).
