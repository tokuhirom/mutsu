use Test;

# https://github.com/tokuhirom/mutsu/issues/23397
# A store through a pseudo-package that names a scope reaches the variable of
# that scope, in every spelling.

plan 45;

{
    my $d is dynamic = 1;
    my sub plain   { CALLERS::<$d> = 5 }
    my sub caller  { CALLER::<$d> = 6 }
    my sub name    { $CALLERS::d = 7 }
    my sub step    { CALLERS::<$d>++ }
    my sub before  { ++$CALLER::d }
    my sub add     { CALLERS::<$d> += 4 }
    my sub succ    { CALLER::<$d> .= succ }
    plain;  is $d, 5, 'CALLERS::<$d> =';
    caller; is $d, 6, 'CALLER::<$d> =';
    name;   is $d, 7, '$CALLERS::d =';
    is step(), 7, 'CALLERS::<$d>++ answers the old value';
    is $d, 8, '... and steps the variable';
    is before(), 9, '++$CALLER::d answers the new value';
    is $d, 9, '... and steps the variable';
    add;    is $d, 13, 'CALLERS::<$d> +=';
    succ;   is $d, 14, 'CALLER::<$d> .= succ';
    my sub value { my $r = ($CALLER::d = 3); $r }
    is value(), 3, 'the store is an expression';
    is $d, 3, '... that stores';
    my sub outer-most { CALLERS::CALLERS::<$d> = 21 }
    my sub between { outer-most }
    between;
    is $d, 21, 'CALLERS::CALLERS::';
}

{
    my $d is dynamic = 1;
    my sub own   { my $d is dynamic = 2; CALLERS::<$d> = 5; $d }
    my sub plain { my $d = 2; $CALLER::d = 6; $d }
    my sub param($d) { CALLER::<$d> = 7; $d }
    is own(), 2, 'the routine keeps its own variable of the name';
    is $d, 5, '... and the caller gets the value';
    is plain(), 2, 'also one that is not dynamic';
    is $d, 6, '... and the caller gets the value';
    is param(3), 3, 'also a parameter';
    is $d, 7, '... and the caller gets the value';
}

{
    my $d = 1;
    my sub any-lexical { CALLERS::<$d> = 5 }
    any-lexical;
    is $d, 5, 'CALLERS:: takes a variable that is not dynamic';
    my sub missing { CALLERS::<$no-such-name> = 5 }
    throws-like { missing }, Exception, message => /'immutable Nil'/, 'a name nobody has holds no container';
}

{
    my $d = 1;
    my sub refused { CALLER::<$d> = 6 }
    refused;
    CATCH { default { isa-ok $_, X::Caller::NotDynamic, 'CALLER:: does not' } }
}

{
    my Int $d is dynamic = 1;
    my sub wrong { CALLERS::<$d> = "x" }
    throws-like { wrong }, X::TypeCheck::Assignment, 'the declared type is checked';
    is $d, 1, '... and nothing is stored';
}

{
    my $*d = 1;
    my sub callers { CALLERS::<$*d> = 5 }
    my sub dynamic { DYNAMIC::<$*d> = 6 }
    my sub own { my $*d = 3; CALLERS::<$*d> = 7; $*d }
    callers; is $*d, 5, 'CALLERS::<$*d> =';
    dynamic; is $*d, 6, 'DYNAMIC::<$*d> =';
    is own(), 3, 'a dynamic of the routine is left alone';
    is $*d, 7, '... and the one of its caller is stored to';
}

{
    my @d is dynamic = 1;
    my %d is dynamic;
    my sub assign  { CALLER::<@d> = 5, 6 }
    my sub name    { @CALLER::d = 3, 4 }
    my sub push    { @CALLER::d.push(9) }
    my sub element { @CALLER::d[0] = 8 }
    my sub each    { for @CALLER::d { $_++ } }
    my sub key     { %CALLER::d<a> = 3 }
    my sub pairs   { CALLERS::<%d> = b => 1 }
    assign;  is-deeply @d, [5, 6], 'CALLER::<@d> = stores into the array';
    name;    is-deeply @d, [3, 4], '@CALLER::d =';
    push;    is-deeply @d, [3, 4, 9], '@CALLER::d.push';
    element; is-deeply @d, [8, 4, 9], '@CALLER::d[0] =';
    each;    is-deeply @d, [9, 5, 10], 'a loop over @CALLER::d aliases the elements';
    key;     is-deeply %d, %(a => 3), '%CALLER::d<a> =';
    pairs;   is-deeply %d, %(b => 1), 'CALLERS::<%d> =';
}

{
    my $d = 1;
    my @d = 1;
    { OUTER::<$d> = 3 }
    is $d, 3, 'OUTER::<$d> = in a block';
    { OUTER::<$d>++ }
    is $d, 4, 'OUTER::<$d>++';
    { CALLERS::<$d> = 6 }
    is $d, 6, 'the callers of a block are its outer scopes';
    my sub shadow { my $d = 2; OUTER::<$d> = 5; $d }
    is shadow(), 2, 'OUTER:: past a shadow leaves the shadow alone';
    is $d, 5, '... and stores to the outer variable';
    my sub outers { OUTERS::<$d> = 7 }
    outers;
    is $d, 7, 'OUTERS::<$d> =';
    my sub list { OUTER::<@d> = 5, 6 }
    list;
    is-deeply @d, [5, 6], 'OUTER::<@d> = stores into the array';
    my sub lexical { LEXICAL::<$d> = 8 }
    lexical;
    is $d, 8, 'LEXICAL::<$d> =';
}

my $unit = 1;
my @unit = 1;
sub scalar-of-unit { UNIT::<$unit> = 3 }
sub array-of-unit  { UNIT::<@unit> = 3, 4 }
scalar-of-unit;
is $unit, 3, 'UNIT::<$x> =';
array-of-unit;
is-deeply @unit, [3, 4], 'UNIT::<@x> =';
{ $UNIT::unit = 5 }
is $unit, 5, '$UNIT::x =';
