use Test;

# The variable behind `LEXICAL::`, `DYNAMIC::`, `::<$x>` and `OUR::{...}` (#24603).

plan 34;

my $x = 3;
my $y = 3;
ok ::<$x> =:= $x, '::<$x> is the variable';
ok LEXICAL::<$x> =:= $x, 'LEXICAL::<$x>';
ok $LEXICAL::x =:= $x, '$LEXICAL::x';
ok $x =:= ::<$x>, 'on the right';
ok $MY::x =:= $x, '$MY::x';
nok ::<$y> =:= $x, 'another variable is not';
sub in-routine { (::<$x> =:= $x, $LEXICAL::x =:= $x) }
is-deeply in-routine(), (True, True), 'in a routine';
{ ok ::<$x> =:= $x, 'in a block' }

sub same($a is rw) { $a =:= $x }
ok same(LEXICAL::<$x>), 'LEXICAL::<$x> binds to an `is rw` parameter';
ok same($LEXICAL::x), '$LEXICAL::x does';

my $q is dynamic = 5;
is EVAL('$DYNAMIC::q'), 5, '$DYNAMIC::x in an EVAL';
is EVAL('$LEXICAL::q'), 5, '$LEXICAL::x in an EVAL';
sub ev { my $own = 6; EVAL('$LEXICAL::own') }
is ev(), 6, 'of a routine around the EVAL';

# Declared further down than the closure that reads it.
sub later($v) { my $read = sub { $DYNAMIC::a }; my $a is dynamic = $v; $read() }
is later(4), 4, '$DYNAMIC::a';
-> $v { my $any = sub { $DYNAMIC::a }; my $mid = sub { my $u = 1; $any() };
    my $a is dynamic = $v; is $mid(), 4, '$DYNAMIC::a through a second closure' }(4);
sub later-lexical($v) { my $read = { $LEXICAL::a }; my $a = $v; $read() }
is later-lexical(7), 7, '$LEXICAL::a';
sub later-array { my $read = sub { @LEXICAL::a }; my @a = 4, 5; $read() }
is-deeply later-array(), [4, 5], '@LEXICAL::a';
sub later-hash { my $read = sub { %LEXICAL::h }; my %h = :b; $read() }
is-deeply later-hash(), {:b}, '%LEXICAL::h';
sub later-step { my $step = sub { $LEXICAL::a++; $LEXICAL::a }; my $a = 4; ($step(), $a) }
is-deeply later-step(), (5, 5), '$LEXICAL::a++';
sub later-store { my $set = sub { $LEXICAL::a = 7 }; my $a = 4; ($set(), $a) }
is-deeply later-store(), (7, 7), '$LEXICAL::a = 7';

my $stored = 1;
sub store { $LEXICAL::stored = 8 }
is store(), 8, 'an assignment as the last statement gives its value';
is $stored, 8, '... and stores';
is-deeply $LEXICAL::nope, Nil, 'no such variable is Nil';
is-deeply @LEXICAL::x, Nil, 'nor an array of that name';

# An entry of `OUR::` that no `our @a` made is a Scalar.
my $key = '@pp-a';
OUR::{$key} = [1, 2];
is OUR::{$key}.raku, '$[1, 2]', 'an Array in an entry is one item';
is OUR::{$key}.VAR.^name, 'Scalar', 'the entry is a Scalar';
OUR::{$key}.push(3);
is @OUR::pp-a.elems, 3, 'it is the array behind @OUR::';
OUR::{$key} = [4];
is OUR::{$key}.raku, '$[4]', 'it can be assigned again';
OUR::{'%pp-h'} = {a => 1};
is OUR::{'%pp-h'}.raku, '${:a(1)}', 'a Hash';
my $number = '@pp-n';
OUR::{$number} = 5;
is OUR::{$number}.raku, '5', 'a number stays one';
OUR::<@pp-l> = 5;
is OUR::<@pp-l>.raku, '5', 'under a key written out';

our @declared = 1;
my $declared = '@declared';
throws-like { OUR::{$declared} = [3] }, Exception, message => /'immutable value'/,
    'the entry of an `our @a` is the Array itself';
throws-like { OUR::<@declared> = [3] }, Exception, message => /'immutable value'/,
    '... under a key written out';
is-deeply @declared, [1], '... which keeps its elements';
