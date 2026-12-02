use Test;

# #19830: a lazily pulled `gather` that suspends at a `take` used in the
# middle of an expression (`10 + take $i`) resumes the rest of that expression
# and of the iteration. The resume record carries the operand stack the
# expression left under the call, plus the value the `take` returns. Before,
# the iteration's tail was dropped.

plan 5;

sub run(&code) {
    my @out;
    my $*OUT = class { method print(*@a) { @out.push: @a.join } }.new;
    code();
    @out.join
}

is run({
    my \s = gather { for ^4 -> $i { my $v = 10 + take $i; say "v=$v" } };
    say s[0]; say s[1]; say s[3];
}), "0\nv=10\n1\nv=11\nv=12\n3\n", 'a take mid-expression inside a for loop';

is run({
    my \s = gather { my $v = 10 + take 1; say "v=$v"; take 2 };
    say s[0]; say s[1];
}), "1\nv=11\n2\n", 'a take mid-expression at the gather body top level';

is run({
    my \s = gather { for ^3 -> $i { try { my $v = 100 + take $i; say "t=$v" } } };
    say s[0]; say s[2];
}), "0\nt=100\nt=101\n2\n", 'a take mid-expression inside a try in a loop';

is run({
    my \s = gather { for ^2 -> $i { for ^2 -> $j { say "r=" ~ (1 + take "$i$j") } } };
    say s[0]; say s[3];
}), "00\nr=1\nr=2\nr=11\n11\n", 'a take mid-expression in nested loops';

is-deeply (gather { for ^3 -> $i { take 2 * take $i } }).head(4).List,
    (0, 0, 1, 2), 'the value a take returns feeds an outer take';
