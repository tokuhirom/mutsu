# A `state` variable in a thunk belongs to the block around it

The left side of `xx`, the statement after a `gather` or `start` without a block, a loop's condition and a statement with a `while` modifier are not blocks. A `state` variable or `once` written there is now one of the block around it, as in Rakudo:

```raku
say (state $n = 10)++ xx 3;    # (10 11 12), was (10 10 10)
sub f { (once { say "once"; 3 }) xx 2 }
```

In the other direction, one written in the statement of an `ENTER` or `try` inside an `if` or `with` body starts over with each entry of that body.

Two `state` variables of one name in different blocks are no longer mixed up once a program has started a thread.
