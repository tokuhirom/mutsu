use Test;

# A routine persists its `state` variables when it returns, and skips the
# write when the store already holds the variable's cell (#7573). Each way a
# call can change a state variable must survive into the next call.

plan 7;

sub counter() { $++ }
counter() for ^3;
is counter(), 3, 'an anonymous state counter';

sub assigned() { state $n = 0; $n = $n + 2 }
assigned();
is assigned(), 4, 'a named state scalar reassigned';

sub pushed() { state @a; @a.push(1); @a.elems }
pushed();
is pushed(), 2, 'a state array mutated by a method';

sub hashed() { state %h; %h{%h.elems} = 1; %h.elems }
hashed();
is hashed(), 2, 'a state hash grown by subscript';

{
    use MONKEY-SEE-NO-EVAL;
    sub evaled() { state $e = 1; EVAL '$e *= 3'; $e }
    evaled();
    is evaled(), 9, 'a state scalar written by EVAL';
}

sub named(:$step = 1) { state $t = 0; $t += $step }
named(:step(5));
is named(:step(5)), 10, 'a routine with a named parameter';

sub early($stop) { return 'early' if $stop; state $late = 5; $late++ }
early(True);
is early(False), 5, 'a return before the declaration leaves it uninitialized';
