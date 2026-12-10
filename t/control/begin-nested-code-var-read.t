use Test;

plan 7;

# A BEGIN nested in a routine that reads a routine of its scope as `&name`
# through a call or a read-only method chain ending in a plain value keeps
# nothing of the routine past its run, so it runs at parse time (#20166). One
# that keeps the routine (stores `&name`, or calls it from a closure) still
# runs in the prologue, with the same result. None of the routines is ever
# called.

my ($call, $multi-call, $elems, $sig, $name, $stored, $closure);

sub calls-code { sub cc($x) { $x + 1 }; BEGIN $call = &cc(41) }
is $call, 42, 'a call through the code object';

sub calls-multi {
    proto sub cm(|) {*}
    multi sub cm(Int $x) { $x * 2 }
    multi sub cm(Str $x) { $x x 2 }
    BEGIN $multi-call = &cm(21) ~ &cm('a');
}
is $multi-call, '42aa', 'a call of a multi through its code object';

sub reads-candidates {
    proto sub rc(|) {*}
    multi sub rc(Int) { 1 }
    multi sub rc(Str) { 2 }
    multi sub rc(Rat) { 3 }
    BEGIN $elems = &rc.candidates.elems;
}
is $elems, 3, 'the number of candidates';

sub reads-signature { sub rs(Int $a, :$b) { }; BEGIN $sig = &rs.signature.raku ~ ' ' ~ &rs.arity }
is $sig, ':(Int $a, :$b) 1', 'the signature and arity';

sub reads-name { sub rn { }; BEGIN $name = &rn.name }
is $name, 'rn', 'the name';

sub stores-code { sub sc { 's' }; BEGIN $stored = &sc }
is $stored(), 's', 'a BEGIN storing the routine still gets it';

sub closes-over { sub co { 'c' }; BEGIN $closure = { co() } }
is $closure(), 'c', 'a BEGIN making a closure that calls the routine still gets it';
