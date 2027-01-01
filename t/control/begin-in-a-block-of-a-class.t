use Test;

# What a block in the body of a class declares beside a `BEGIN`.

plan 26;

# A `has` in a block declares its attribute with the class.

class A1 { { has $.a = 3 } }
is A1.new.a, 3, 'an attribute in a block';
class A2 { { has $.a = 3; BEGIN { 1 } } }
is A2.new.a, 3, '... beside a BEGIN';
my @ran;
class A3 { if 1 { has $.a = 3; BEGIN { my $x = 1 }; @ran.push: 'b' } }
is A3.new.a, 3, '... in a conditional';
is @ran, ['b'], '... whose statements run';
class A4 { if 0 { has $.a = 3 } }
is A4.new.a, 3, '... in a branch that does not run';
class A5 { { has $!a = 3; method m { $!a }; BEGIN { 1 } } }
is A5.new.m, 3, 'a private one that a method of the block reads';
class A6 { { { has $.a = 3; BEGIN { 1 } } }; { has $.c = 5 } }
is A6.new.a + A6.new(c => 9).c, 12, 'deeper, and in two blocks';
class A7 { for 1, 2 { has $.a = 3 } }
is A7.^attributes.elems, 1, 'in a loop, once';

# A constant whose value no source spells as one literal, beside a method in a
# block.

class K1 { constant k1 = [1, 2]; { method y { k1 } } }
is-deeply K1.y, [1, 2], 'an array';
class K2 { constant k2 = (1, 2); { method y { k2 } } }
is-deeply K2.y, (1, 2), 'a list';
class K3 { constant k3 = {a => 1}; { method y { k3 } } }
is-deeply K3.y, {a => 1}, 'a hash';
class K4 { constant k4 = BEGIN [1, 2]; { method y { k4 } } }
is-deeply K4.y, [1, 2], 'an array of a BEGIN';
class K5 { constant k5 = 1..3; { method y { k5 } } }
is-deeply K5.y, 1..3, 'a range';
class K6 { constant k6 = (a => 2); { method y { k6 } } }
is-deeply K6.y, (a => 2), 'a pair';
class K7 { constant k7 = [1, [2, (3, 4)]]; { method y { k7 } } }
is-deeply K7.y, [1, [2, (3, 4)]], 'a nested one';

# What a `BEGIN` stored into a variable of the block, in a method of the block.

class V1 { { my @b; BEGIN { @b.push(9) }; method z { @b } } }
is-deeply V1.z, [9], 'an array';
class V2 { { my %b; BEGIN { %b<a> = 9 }; method z { %b } } }
is-deeply V2.z, {a => 9}, 'a hash';
class V3 { { my $b; BEGIN { $b = [1] }; method z { $b } } }
is-deeply V3.z, [1], 'a scalar';
class V4 { { my @b; BEGIN { @b.push(1) }; method z { @b }; method y { @b.push(3) } } }
V4.y;
is-deeply V4.z, [1, 3], 'an array that another method stores into';
class V5 { if 1 { my @b; BEGIN { @b.push(1) }; method z { { @b }() } } }
is-deeply V5.z, [1], 'through a block of the method';
class V6 { { my @b; BEGIN { @b.push(1) }; method z { @b }; @b.push(2) } }
is-deeply V6.z, [1, 2], 'with what the block adds';

# A variable of the file keeps its value.

my $f1 = 3;
class F1 { { { method m {}; my sub s { BEGIN { 1 } } }; BEGIN { $f1; 1 } } }
is $f1, 3, 'a file variable after a BEGIN in an outer block';
our $f2 = 3;
class F2 { for ^2 { { { method m {}; my sub s { BEGIN { 1 } } } }; BEGIN { $f2 } } }
is $f2, 3, 'an our variable';
our @f3 = 3;
class F3 { { { method m { BEGIN { 1 } } }; BEGIN { @f3 } } }
is-deeply @f3, [3], 'an our array';
{
    my $w;
    CONTROL { when CX::Warn { .resume } }
    my $f4 = 3;
    is EVAL('my $z = 3; module F4 { { { method m {}; my sub s { BEGIN { 1 } } }; BEGIN { $z; 1 } } }; $z'),
        3, 'a module';
    is EVAL('our $z9 = 3; module F5 { for ^2 { { { method m {}; my sub s { BEGIN { 1 } } } }; BEGIN { $z9 } } }; $z9'),
        3, 'a module in a loop';
}
