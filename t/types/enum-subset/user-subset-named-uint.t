use Test;

# A subset the program declares under the core name `UInt` decides by its own
# `where`: smartmatch, parameter binding (plain and on the light call path),
# multi dispatch and typed variables all used to answer with core `UInt`
# (`* >= 0`) instead (#21450).

plan 12;

subset UInt of Int where * > 5;

nok 3 ~~ UInt, 'smartmatch runs the user subset';
ok 7 ~~ UInt, '... and accepts what its where accepts';

multi s(UInt $k) { 'big' }
multi s($k)      { 'small' }
is s(3), 'small', 'multi dispatch rejects a value the user subset refuses';
is s(9), 'big', '... and picks the subset candidate otherwise';

multi m(UInt $k) { 'big' }
multi m(Int $k)  { 'int' }
is m(2), 'int', 'an Int candidate takes what the user UInt refuses';
is m(10), 'big', '... and the subset candidate the rest';

sub t(UInt $k) { $k }
for ^2 {
    nok (try t(3)).defined, "a typed parameter refuses 3 (call {$_ + 1})";
    is t(8), 8, "... and binds 8 (call {$_ + 1})";
}

my UInt $v;
throws-like { $v = 3 }, X::TypeCheck::Assignment, 'a typed variable refuses 3';
$v = 10;
is $v, 10, '... and stores 10';
