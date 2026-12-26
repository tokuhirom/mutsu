use Test;

# `&?BLOCK` in statements that run in place: the mainline of a unit, the body
# of a package and a code block in a regex (#24339).

plan 20;

my $mainline = &?BLOCK;
isa-ok $mainline, Block, 'the mainline of the unit';
ok $mainline === &?BLOCK, 'it is one object';
if 1 { ok &?BLOCK === $mainline, 'an if is a part of the mainline' }
for 1 { ok &?BLOCK !=== $mainline, 'a for has a block of its own' }
{ ok &?BLOCK !=== $mainline, 'so has a bare block' }
is &?BLOCK.arity, 0, 'the mainline takes no arguments';

# A call runs the statements again.
is EVAL('our $runs = 0 unless $runs; my $local = 5; $local++; &?BLOCK() if ++$runs < 3; "$runs $local"'),
    '3 6', 'a call of the mainline';
is EVAL('sub twice { $_ * 2 given @_[0] }; class In { }; my $x = twice(4); &?BLOCK.^name ~ $x ~ In.^name'),
    'Block8In', 'beside declarations';

my @seen;
package P { @seen.push: &?BLOCK; { @seen.push: &?BLOCK } }
isa-ok @seen[0], Block, 'the body of a package';
ok @seen[0] !=== @seen[1], 'a block in it';
class C {
    has $.x = 3;
    my $self = &?BLOCK;
    @seen.push: $self, &?BLOCK;
    method m { &?BLOCK.name }
}
isa-ok @seen[2], Block, 'the body of a class';
ok @seen[2] === @seen[3], 'it is one object, too';
is C.new.x, 3, 'its attributes are declared once';
is C.new.m, 'm', 'a method answers itself';
module M { our $name = &?BLOCK.^name }
is $M::name, 'Block', 'the body of a module';

my $in-regex;
ok 'ab' ~~ /a { $in-regex = &?BLOCK } b/, 'a match with a code block';
isa-ok $in-regex, Block, 'a code block in a regex';
ok 'ab' ~~ /a <?{ $in-regex = &?BLOCK.^name; 1 }> b/, 'a match with an assertion';
is $in-regex, 'Block', 'an assertion in a regex';

my @once;
{ INIT @once.push: 1; my $block = &?BLOCK }
is @once.elems, 1, 'an INIT beside it runs once';
