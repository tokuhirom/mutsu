use Test;

# Up to 6.d, `DYNAMIC::<$x>` for a name without `*` is looked up in the scopes
# around the code that spells it, not in the calling frames (#24404).

plan 41;

sub r { DYNAMIC::<$y> }
sub r-name { $DYNAMIC::y }
sub r-key($k) { DYNAMIC::{$k} }
sub r-symbol { $::('DYNAMIC::y') }
my $y = 1;
sub traited() { my $y is dynamic = 5; r() }
sub plain() { my $y = 5; r() }
is traited(), 1, 'a caller\'s `is dynamic` variable is not found';
is plain(), 1, 'nor a plain one';
is (sub { my $y = 5; r-name() })(), 1, '$DYNAMIC::y';
is (sub { my $y = 5; r-key('$y') })(), 1, 'a key known at run time';
is (sub { my $y = 5; r-symbol() })(), 1, 'a symbolic name';

sub q { DYNAMIC::<$z> }
sub q-key($k) { DYNAMIC::{$k} }
sub q-exists { DYNAMIC::<$z>:exists }
sub q-exists-key($k) { DYNAMIC::{$k}:exists }
{
    my $z = 5;
    is-deeply q(), Nil, 'a name only a caller has';
    is-deeply q-key('$z'), Nil, 'by a key';
    is-deeply q-exists(), False, ':exists';
    is-deeply q-exists-key('$z'), False, ':exists by a key';
}
is-deeply (sub { DYNAMIC::<$y>:exists })(), True, ':exists of a variable around';
is-deeply (sub ($k) { DYNAMIC::{$k}:exists })('$y'), True, 'by a key';

sub around() { my $z = 6; sub inner { DYNAMIC::<$z> }; inner() }
is around(), 6, 'the routine around';
sub run(&c) { my $y = 7; my @l = 8; c() }
is run({ DYNAMIC::<$y> }), 1, 'a block called elsewhere';
is run({ my $k = '$y'; DYNAMIC::{$k} }), 1, 'by a key';
my @l = 1, 2;
is-deeply run({ DYNAMIC::<@l> }), [1, 2], 'an array';
is run({ @DYNAMIC::l.elems }), 2, '@DYNAMIC::l';
is-deeply run({ DYNAMIC::<$y @l> }), (1, [1, 2]), 'a slice';
is (1, 2).map({ DYNAMIC::<$y> }).join, '11', 'in a `.map`';
class A { method m { DYNAMIC::<$y> } }
is run({ A.new.m }), 1, 'in a method';

sub callee { 'outer' }
sub c { DYNAMIC::<&callee>() }
sub shadows { my sub callee { 'inner' }; c() }
is shadows(), 'outer', 'a routine';

sub store { DYNAMIC::<$y> = 9 }
sub store-key($k) { DYNAMIC::{$k} = 10 }
sub store-name { $DYNAMIC::y = 11 }
sub step { DYNAMIC::<$y>++ }
{
    my $y = 5;
    store();
    is $y, 5, 'a store leaves the caller\'s variable alone';
    is OUTER::<$y>, 9, 'and reaches the one around the code';
    store-key('$y');
    is OUTER::<$y>, 10, 'by a key';
    store-name();
    is OUTER::<$y>, 11, '$DYNAMIC::y = 11';
    step();
    is OUTER::<$y>, 12, '++';
    is $y, 5, 'the caller\'s is still what it was';
}
sub store-nowhere { DYNAMIC::<$nowhere> = 1 }
throws-like { my $nowhere = 2; store-nowhere() }, Exception,
    message => /'immutable Nil'/, 'a store to a name the code does not see';

# A `*` name goes through the calling frames.
sub d { DYNAMIC::<$*d> }
sub d-key($k) { DYNAMIC::{$k} }
sub d-key-store($k) { DYNAMIC::{$k} = 4 }
{
    my $*d = 3;
    is d(), 3, '$*d of a caller';
    is d-key('$*d'), 3, 'by a key';
    is-deeply (sub ($k) { DYNAMIC::{$k}:exists })('$*d'), True, ':exists by a key';
    d-key-store('$*d');
    is $*d, 4, 'a store by a key';
}

# `LEXICAL::` reads the same variable, whether or not the code captured it.
sub lex { LEXICAL::<$late> }
my $late = 2;
is lex(), 2, 'LEXICAL::<$late>, declared behind the routine';
is (1, 2).map({ LEXICAL::<$late> }).join, '22', 'in a `.map`';
is (sub { my $late = 3; lex() })(), 2, 'from a scope with one of its own';

# A block that `.map` and its like run names the scopes it is written in.
sub f {
    my $o = 5;
    {
        my $o = 6;
        is (1, 2).map({ OUTER::<$o> }).join, '66', 'OUTER:: in a `.map`';
        is (1, 2).map({ OUTER::OUTER::<$o> }).join, '55', 'OUTER::OUTER::';
        is (1, 2).map({ if True { OUTER::OUTER::<$o> } }).join, '66', 'in a block inside';
        is (1, 2).map(-> $a { OUTER::<$o> + $a }).join, '78', 'with a parameter';
        is (1, 6).grep({ OUTER::<$o> == $_ }).join, '6', 'in a `.grep`';
        is (1, 6).first({ OUTER::<$o> == $_ }), 6, 'in a `.first`';
        (1,).map({ LEXICAL::<$o> = 7 }).eager;
        is $o, 7, 'a store to LEXICAL::<$o>';
    }
}
f;
