use Test;

# `.map(...).List` reads its elements lazily, but it is a List: every type
# check answers as for `(1, 2, 3)`, before and after the elements are read.
# `.elems` / `.end` pull what is left.

plan 38;

sub check(\x, Str $what) {
    ok  x ~~ List,                      "$what ~~ List";
    ok  x ~~ Positional,                "$what ~~ Positional";
    nok x ~~ Sequence,                  "$what !~~ Sequence";
    nok x ~~ PositionalBindFailover,    "$what !~~ PositionalBindFailover";
    ok  x.isa(List),                    "$what .isa(List)";
    nok x.isa(Seq),                     "$what not .isa(Seq)";
    nok x.isa(Array),                   "$what not .isa(Array)";
    nok x.does(Sequence),               "$what does not Sequence";
}

check((1, 2, 3), 'a stored List');
check((1..3).map(* + 1).List, 'an unread List');
my $held = (1..3).map(* + 1).List;
check($held, 'a $-held List');
is $held.elems, 3, 'its elements are read';
check($held, 'a read List');

throws-like { sub (Sequence $x) { }((1..3).map(* + 1).List) },
    X::TypeCheck::Binding, 'a Sequence parameter refuses it';

my $ran = 0;
my $l = (1..4).map({ $ran++; $_ }).List;
is $ran, 0, 'nothing has run before the count';
is $l.end, 3, '.end counts all elements';
is $l.elems + $ran, 8, '.elems does not run the block again';

dies-ok { (1..3).map({ die 'no' }).List.elems }, 'an exception in the block reaches the caller of .elems';
