use Test;

plan 47;

# A block in a variable whose optional or named parameters a call leaves out,
# or passes in another order.

my &opt = -> $a, $b = 2 { $a * 10 + $b };
is opt(1), 12, 'a default';
is opt(1, 3), 13, 'an argument for it';
is opt(1), 12, '... and the default again';
dies-ok { opt() }, 'the required parameter is missing';
dies-ok { opt(1, 2, 3) }, 'one argument too many';
dies-ok { opt(1, :b(2)) }, 'the optional parameter is not a named one';

my &kinds = -> $a = 'x', $b = 1.5, $c = True { "$a $b $c" };
is kinds(), 'x 1.5 True', 'defaults of several types';
is kinds('y'), 'y 1.5 True', '... the first passed';
is kinds('y', 2, False), 'y 2 False', '... all passed';

my &may = -> $a, $b? { $b.raku };
is may(1), 'Mu', 'an optional parameter without a default';
is may(1, 2), '2', '... passed';
is may(1, Nil), 'Nil', '... passed a Nil';
is may(1, Int), 'Int', '... passed a type object';

my &named = -> $a, :$b { "$a {$b // '-'}" };
is named(1), '1 -', 'a named parameter left out';
is named(1, b => 2), '1 2', '... passed';
is named(1, :b(3)), '1 3', '... as an adverb';
is named(:b(4), 1), '1 4', '... first';
is named(1, :b), '1 True', '... as a flag';
is named(1, :!b), '1 False', '... negated';
{
    my $b = 7;
    is named(1, :$b), '1 7', '... from a variable';
    $b = 8;
    is named(1, :$b), '1 8', '... which changed';
}
is named(1, |(b => 5)), '1 5', '... in a slip';
is named(1, |%(b => 6)), '1 6', '... in a slipped hash';
is named(1, :b(1), :b(2)), '1 2', 'the last of two';
throws-like { named(1, :c(2)) }, X::AdHoc, 'an unknown name', message => /'Unexpected named argument'/;
dies-ok { named(1, 'b' => 2) }, 'a quoted key is a positional pair';
dies-ok { named(1, (b => 2)) }, '... and so is one in parentheses';
is named((b => 2)), "b\t2 -", 'a pair as the first argument';

my &first = -> :$b = 5, *@ { $b };
is first(), 5, 'a named parameter beside a slurpy';
my &both = -> :$x = 1, :$y = 'z' { "$x$y" };
is both(), '1z', 'only named parameters';
is both(:y<w>), '1w', '... one passed';
is both(:y<w>, :x(2)), '2w', '... both, in another order';
my &must = -> :$b! { $b };
is must(:b(1)), 1, 'a required named parameter';
dies-ok { must() }, '... left out';
my &typed = -> $a, Int :$n = 3 { $a + $n };
is typed(1), 4, 'a typed named parameter';
is typed(1, :n(5)), 6, '... passed';
dies-ok { typed(1, :n<x>) }, '... with the wrong type';
is typed(1), 4, '... and left out again';

# the argument, not its variable
my @a = 1, 2;
my &hold = -> $l, :$m { my $s = $m; $s };
is hold(0, :m(@a)).elems, 2, 'an array by name';
hold(0, :m(@a)).push(3);
is @a.elems, 3, '... is the array';
my &items = -> :$m { $m };
is items(:m(@a)).raku, '$[1, 2, 3]', '... as one item';
my &ro = -> $a, $b = 2 { $b = 3 };
dies-ok { ro(1) }, 'a parameter is read-only';

# captures
my $k = 10;
my &cap = -> $a, :$b = 1 { $a + $b + $k };
is cap(1), 12, 'with a captured variable';
$k = 20;
is cap(1, :b(2)), 23, '... which changed';
my &shadow = -> $a, :$k = 1 { $a + $k };
is shadow(1), 2, 'a named parameter hides an outer variable';
sub through(&f) { my $b = 99; f(1) }
is through(&named), '1 -', "the caller's variable is not the parameter";
is (^3).map({ opt($_) }).join(','), '2,12,22', 'in a loop';
