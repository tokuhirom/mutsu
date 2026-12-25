use Test;

# A loop used as an expression collects its iterations' values in a sequence
# of its own; a `take` in its body goes to the gather around it (#23967).

plan 30;

is-deeply (gather { my $i = 0; my @r = do while $i < 3 { take $i; $i++; $i * 10 }; take @r.raku }).List,
    (0, 1, 2, '[10, 20, 30]'), 'take in `do while`';
is-deeply (gather { my $i = 0; my @r = do until $i > 2 { take $i; $i++; $i * 10 }; take @r.raku }).List,
    (0, 1, 2, '[10, 20, 30]'), 'take in `do until`';
is-deeply (gather { my $i = 0; my @r = do loop { last if $i > 2; take $i; $i++; $i * 10 }; take @r.raku }).List,
    (0, 1, 2, '[10, 20, 30]'), 'take in `do loop`';
is-deeply (gather { my $i = 0; my @r = do repeat { take $i; $i++; $i * 10 } while $i < 3; take @r.raku }).List,
    (0, 1, 2, '[10, 20, 30]'), 'take in `do repeat`';
is-deeply (gather { my $i = 0; my @r = do while $i < 3 { take $i; $i++; next if $i == 2; $i * 10 }; take @r.raku }).List,
    (0, 1, 2, '[10, 30]'), 'take before a `next`';
is-deeply (gather {
    my $j = 0;
    my @o = do while $j < 2 { $j++; my $i = 0; my @r = do while $i < 2 { take "$j$i"; $i++; $i }; @r.join };
    take @o.raku;
}).List, ('10', '11', '20', '21', '["12", "12"]'), 'take passes two loops by';
is-deeply (gather { my $i = 0; for (do while $i < 2 { take $i; $i++; "v$i" }) { take $_ } }).List,
    (0, 'v1', 1, 'v2'), 'a loop pulled by a `for` interleaves';
is-deeply (gather { my $i = 0; my $r := do while $i < 2 { take "t$i"; $i++; $i }; take 'x'; take $r.raku }).List,
    ('x', 't0', 't1', '(1, 2).Seq'), 'a bound loop runs when it is read';
sub f { my $i = 0; my @r = do while $i < 2 { take $i; $i++; $i * 10 }; @r }
is-deeply (gather { take f().raku }).List, (0, 1, '[10, 20]'), 'the gather may be in a caller';

{
    my $s := gather { loop { my $i = 0; my @r = do while $i < 2 { take $i; $i++; 1 } } };
    is-deeply $s[^5], (0, 1, 0, 1, 0), 'an endless gather still stops';
}
throws-like { my $i = 0; my @r = do while $i < 3 { $i++; take $i } }, X::ControlFlow,
    'take without a gather is refused in such a loop', illegal => 'take';

# The value of an iteration.
sub collect(&loop) { loop().raku }
is-deeply collect({ my $i = 0; my @r = do repeat { $i++; $i * 10 } while $i < 3; @r }), '[10, 20, 30]', '`do repeat` collects';
is-deeply collect({ my $i = 0; my @r = do while $i < 2 { $i++; my $x = $i * 2 }; @r }), '[2, 4]', 'a declaration';
is-deeply collect({ my $i = 0; my $y; my @r = do while $i < 2 { $i++; $y = $i * 2 }; @r }), '[2, 4]', 'an assignment';
is-deeply collect({ my $i = 0; my $y = 0; my @r = do while $i < 3 { $i++; $y += $i }; @r }), '[1, 3, 6]', 'a compound assignment';
is-deeply collect({ my $i = 0; my @y; my @r = do while $i < 2 { $i++; @y = $i, $i }; @r }), '[[2, 2], [2, 2]]', 'an array assignment';
is-deeply collect({ my $i = 0; my @r = do while $i < 2 { $i++; print '' }; @r }), '[Bool::True, Bool::True]', 'an output statement';
is-deeply collect({ my $i = 0; my @r = do while $i < 2 { $i++; { $i * 7 } }; @r }), '[7, 14]', 'a block';
is-deeply collect({ my $i = 0; my @r = do while $i < 2 { $i++; my ($a, $b) = $i, 5 }; @r }), '[(1, 5), (2, 5)]', 'a list declaration';
is-deeply collect({ my $i = 0; my @r = do while $i < 2 { $i++; for 1..2 { $_ } }; @r }), '[Any, Any]', 'a nested loop has none';

# `take` answers what it took, also as the last statement of a block.
is-deeply (gather { my $i = 0; my @r = do while $i < 2 { $i++; take $i }; take @r.raku }).List, (1, 2, '[1, 2]'), 'in `do while`';
is-deeply (gather { my @r = do for 1..2 { take $_ }; take @r.raku }).List, (1, 2, '[1, 2]'), 'in `do for`';
is-deeply (gather { my $r = do { take 5 }; take $r.raku }).List, (5, '5'), 'in `do`';
is-deeply (gather { my $r = do if 1 { take 5 }; take $r.raku }).List, (5, '5'), 'in `if`';
is-deeply (gather { sub g { take 5, 6 }; take g().raku }).List, ((5, 6), '(5, 6)'), 'in a sub';
is-deeply (gather { my $q = 5; my $r = do { take-rw $q }; take $r.raku }).List, (5, '5'), '`take-rw`';
is-deeply (gather { my @r = (1..2).map({ take 5 }); take @r.raku }).List, (5, 5, '[5, 5]'), 'in a `.map` block';

# A `.map` block that ends in a loop has no value.
is-deeply (1..2).map({ for 1..2 { $_ } }).List, (Nil, Nil), '`for` ends the block';
is-deeply (1..2).map({ while 0 { } }).List, (Nil, Nil), '`while` ends the block';
is-deeply (1..2).grep({ for 1..2 { $_ } }).List, (), '`.grep` sees no value either';
