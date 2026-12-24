use Test;

# A scope's variables exist from its entry: what a sub stores in one before its
# declaration runs is still there after a declaration without an initializer.

plan 24;

store-scalar();
my $scalar;
is $scalar, 4, 'a scalar at the top of the program';
sub store-scalar { $scalar = 4 }

push-one(); push-one();
my @array;
is @array.join(','), '1,1', 'an array';
@array.push: 2;
is count-array(), 3, 'the sub and the scope go on with one array';
sub push-one { @array.push: 1 }
sub count-array { @array.elems }

count-key(); count-key();
my %hash;
is %hash<a>, 2, 'a hash';
sub count-key { %hash<a>++ }

set-typed();
my Int $typed;
is $typed, 7, 'a typed scalar';
dies-ok { $typed = 'x' }, 'keeps its type';
sub set-typed { $typed = 7 }

set-again();
my $initialized = 1;
is $initialized, 1, 'an initializer replaces the value';
set-again();
is $initialized, 9, 'and the sub stores into the same variable';
sub set-again { $initialized = 9 }

sub in-sub { count(); count(); my $n; sub count { $n++ }; $n }
is in-sub(), 2, 'in a sub';
is in-sub(), 2, 'which starts over at the next call';

{
    my @r = later(), later(), later(); my $v; sub later { $v++ };
    is @r.join(' '), '0 1 2', 'in a bare block';
    is $v, 3, 'with the value after it';
}

my @seen;
for 1, 2 { bump(); bump(); my $n; sub bump { $n++ }; @seen.push: $n };
is @seen.join(' '), '2 2', 'each iteration of a loop has its own';

if 1 { fill(); my $x; is $x, 5, 'in an if block'; sub fill { $x = 5 } }

my $do = do { my @r = (^3).map({ next-one() }); my $v; sub next-one { $v++ }; @r };
is $do.join(' '), '0 1 2', 'in a do block';

my &block = { set-it(); my $a; my $was = $a; $a = 1; sub set-it { $a = 4 }; $was };
is block() ~ block(), '44', 'in a block that is called twice';

my $outer = 'outer';
{ set-inner(); my $outer; is $outer, 'inner', 'a variable that hides an outer one'; sub set-inner { $outer = 'inner' } }
is $outer, 'outer', 'which keeps its value';

nothing();
my $untouched;
nok $untouched.defined, 'a variable no one stored into is undefined';
sub nothing { $untouched }

nothing-typed();
my Str $untouched-typed;
ok $untouched-typed === Str, 'or its type';
sub nothing-typed { $untouched-typed.defined }

is EVAL('sub f(&b) { b(1) }; f -> $ { my @r = baz(), baz(); my $a; sub baz { $a++ }; @r }').join(' '), '0 1', 'in an EVAL';

my @subs;
for 1, 2 { later-one(); my $n; my $get = sub { $n }; @subs.push: $get; $n ~= 'x'; sub later-one { $n = $_ // 'none' } };
is @subs.map({ .() }).join(' '), 'nonex nonex', 'a closure over it';

class Log does Positional { has @.got; method push($x) { @!got.push($x); "pushed $x" } }
note-it('first');
my @log is Log;
sub note-it($v) { @log.push($v) if $v ne 'first' }
note-it('a');
is @log.push('b'), 'pushed b', 'push on an object in a variable that a sub uses ahead';
is @log.got.join(' '), 'a b', 'leaves the object in the variable';
