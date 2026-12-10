use Test;

# #20869: with a user `multi` of `++`/`--` in scope, the operator is a call,
# and the core candidate that wins for an Int operand must step the
# variable's own container -- on every call, including once the calling
# routine runs on the TRIR tier, which used to hand the operand over as a
# plain value and lose every step after the first.

plan 9;

multi prefix:<++>(Str $x) { "user" }
multi postfix:<-->(Str $x) { "user" }

my $top = 10;
sub bump { ++$top }
bump() for ^20;
is $top, 30, 'prefix ++ from a named sub steps a mainline variable every call';

sub drop { $top-- }
my @old = (drop() for ^5);
is @old.join(','), '30,29,28,27,26', 'postfix -- yields each old value';
is $top, 25, 'postfix -- from a named sub steps a mainline variable every call';

sub outer($n) {
    my $c = $n;
    sub inner { ++$c }
    inner() for ^3;
    $c
}
is outer(5), 8, 'a routine-nested sub steps its enclosing routine\'s variable';
is outer(7), 10, 'and again on a later activation';

sub local-steps {
    my $i = 0;
    ++$i for ^10;
    $i
}
is (local-steps() for ^5).join(','), '10,10,10,10,10', 'a local of the calling routine';

my Num $n;
sub num-step { ++$n }
num-step() for ^3;
is-deeply $n, 3e0, 'an undefined Num variable starts from 0e0';

my $s = "aa";
sub str-step { ++$s }
is (str-step() for ^3).join(','), 'user,user,user', 'the user candidate wins for a Str';
is $s, 'aa', 'and leaves the variable alone';
