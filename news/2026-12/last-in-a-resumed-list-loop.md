# `last` ends a list loop that went back into native code

A `for` over an array or a list that left its native loop once, in a rarely taken branch, and then went back into it could run on after `last`: only the current stretch of items ended, not the loop. `last` now ends the loop.
