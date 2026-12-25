use v6;
use Test;

# Every `our @x` of a package names one container, so a later declaration
# assigns to it (#23622).

plan 16;

our @q = 3;
my @alias := @q;
{ our @q = 5 }
is-deeply @alias, [5], 'a declaration in a block assigns to the container';
if 1 { our @q = 6 }
is-deeply @alias, [6], '... in a branch';
is-deeply @q, [6], '... which the outer name sees';
for 1 { our @q = 7 }
is-deeply @alias, [7], '... in a loop body';
if 1 { our @q; @q.push: 8 }
is-deeply @alias, [7, 8], 'one without an initializer keeps the contents';

our %h = a => 1;
my %alias := %h;
if 1 { our %h = b => 2 }
is-deeply %alias, %(b => 2), 'the same for a hash';
is-deeply %h, %(b => 2), '... under the outer name';

sub declares { our @s = 5; @s }
my @first := declares();
@first.push: 1;
is-deeply @OUR::s, [5, 1], 'a routine returns the package container';
declares();
is-deeply @first, [5], '... and assigns to it when called again';

for ^3 { our @l = $_; @l.push: 1 }
is-deeply @OUR::l, [2, 1], 'a loop body starts from its initializer each time';

module M {
    our @q = 5;
    our sub f { our @q = 6; @q }
}
my @m := @M::q;
is-deeply M::f(), [6], 'a sub that declares the variable of its module again';
is-deeply @m, [6], '... stores to the one container';

my @lex = 3;
sub writes { @lex = 4; @lex }
writes();
{ our @lex = 5 }
is-deeply @lex, [4], 'an our does not take the container of a my';
is-deeply @OUR::lex, [5], '... but its own';

our @inf = 5;
{ our @inf = 1..Inf }
is-deeply @inf[^3], (1, 2, 3), 'a lazy initializer';

EVAL 'our @ev = 5';
is-deeply EVAL('our @ev; @ev'), [5], 'a declaration in another EVAL finds the container';
