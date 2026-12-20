# `my $e := @a[EXPR]` in a loop binds in one step

A bind declaration of an array or hash element, `my $e := @a[$i % 10]`, ran its declaration,
subscript, tag, three marks and store as separate steps in a JIT-compiled loop whenever the key
was computed. Only a literal key (`%h<a>`) had the one-step lane. A key that is a short pure
computation (reads of other variables and constants combined with `+ - * % div`) now takes the
same lane: the key ops compile as usual, and one step does the declaration, the subscript and
seats the element's container. Anything the lane does not take runs the original ops.

On a profiling build (callgrind slope per loop iteration), `my $e := @a[$i % 10]; $x = $e`
went from 7.8k to 4.6k instructions, and the same with a `for ^$n -> $i` loop from 7.6k to
4.5k (#22399).
