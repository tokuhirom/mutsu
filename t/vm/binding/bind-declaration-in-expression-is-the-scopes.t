use Test;
use nqp;

# A `my $c := …` or `my ($a, $b) = …` written inside an expression declares its
# names in the scope around it: a later block that declares the same name again
# has a variable of its own.
plan 20;

sub bound-again { my $x = 5; my $z = ((my $c := $x), (for 1, 2 { my $c := $_ }), "$c $x"); $z[2] }
sub assigned-again { my $x = 5; my $z = ((my $c := $x), (for 1, 2 { my $c = $_ }), "$c $x"); $z[2] }
sub literal { my $z = ((my $c := 5), (for 1, 2 { my $c = $_ }), $c); $z[2] }
sub term-again { my $z = ((my \c = 5), (for 1, 2 { my \c = $_ }), c); $z[2] }
sub array-again { my @s = 1, 2; my $z = ((my @c := @s), (for 7, 8 { my @c := [3, 3] }), "@c[] @s[]"); $z[2] }
sub hash-again { my %s = a => 1; my $z = ((my %c := %s), (for 7, 8 { my %c := { b => 2 } }), %c.keys.join); $z[2] }
sub list-again { my $z = ((my ($a, $b) = 1, 2), (for 7, 8 { my ($a, $b) = $_, 9 }), "$a $b"); $z[2] }
sub bound-list-again { my $z = ((my ($a, $b) := (1, 2)), (for 7, 8 { my $a = $_; my $b := 4 }), "$a $b"); $z[2] }
sub list-with-one { my $z = ((my ($a, $b) = 1, 2), (for 7, 8 { my $b = $_ }), "$a $b"); $z[2] }

for 1, 2 -> $call {
    is bound-again(), '5 5', "a scalar bound again in a loop (call $call)";
    is assigned-again(), '5 5', "a scalar assigned in a loop (call $call)";
    is literal(), 5, "a scalar bound to a value (call $call)";
    is term-again(), 5, "a term (call $call)";
    is array-again(), '1 2 1 2', "an array (call $call)";
    is hash-again(), 'a', "a hash (call $call)";
    is list-again(), '1 2', "a list of variables (call $call)";
}

is bound-list-again(), '1 2', 'a bound list of variables';
is list-with-one(), '1 2', 'one of the variables of a list';

sub in-while {
    my int $i = 0;
    my $x = 5;
    my @got;
    nqp::while($i < 3, nqp::stmts(
        ($i = $i + 1), (my $c := $x), (for 1, 2 { my $c := $_ }), @got.push($c)));
    "@got[]"
}
is in-while(), '5 5 5', 'in the body of an nqp::while';

sub captured {
    my @subs;
    for 1..3 -> $v { my $z = ((my $c := $v), (for 1, 2 { my $c := $_ })); @subs.push({ $c }) }
    @subs>>.().join(' ')
}
is captured(), '1 2 3', 'a closure captures the variable of the scope';

sub alias { my $x = 5; my $z = ((my $c := $x), (for 1, 2 { my $c := $_ })); $c = 6; $x }
is alias(), 6, 'the name stays bound to the variable';

sub nested { my $c = 1; my $in = do { my $z = ((my $c := 4), (for 1, 2 { my $c := $_ })); $c }; "$in $c" }
is nested(), '4 1', 'inside a block that hides an outer variable';
