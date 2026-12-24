use Test;

# `my $t := $_` and `$_ := $x` make one container of the two names, and a
# routine's own `$_` is never the caller's (#23692).

plan 24;

sub answers($code, $expected, $what = $code) {
    is-deeply EVAL($code), $expected, $what;
}

# A name bound to the topic
answers '$_ = 8; my $t := $_; sub f { $t = 3 }; f; $_', 3;
answers 'my $t := $_; $_ = 8; sub f { $_ = 1; $t = 3 }; f; ($_, $t)', (3, 3);
answers '$_ = 8; my $t := $_; my &b = { $t = 3 }; b; $_', 3;
answers '$_ = 8; my $t := $_; class A { method m { $t = 3 } }; A.m; $_', 3;
answers '$_ = 8; my $t := $_; for 3 { $t .= succ }; $_', 9;
answers '$_ = 8; my $t := $_; for 1..3 { $t = $t.succ }; ($_, $t)', (11, 11);
answers '$_ = 8; my $t := $_; (1..2).map({ $t++ }).eager; $_', 10;
answers '$_ = 8; my $t := $_; my @r; for 1..2 { @r.push: $_, $t }; [|@r, $_]', [1, 8, 2, 8, 8];
answers 'sub g { $_ = 8; my $t := $_; my sub f { $t = 3 }; f; $_ }; g', 3;
answers 'sub g { my $t := $_; $_ = 8; $t }; (g, g)', (8, 8);
answers 'my @a = 1, 2; for @a { my $t := $_; my &b = { $t++ }; b }; @a', [2, 3];
{
    $_ = 8;
    my $t := $_;
    for 3 { $t .= succ }
    is $_, 9, 'in the program itself';
    sub f { $_ = 4 }
    f;
    is $t, 9, 'a sub that sets its own topic leaves it alone';
}

# The topic bound to a variable, which only the mainline may do
my $x = 8;
$_ := $x;
sub sets { $_ = 1; $_ }
is sets, 1, 'a sub has a topic of its own';
is $x, 8, 'and leaves the variable alone';
sub counts { $_++ }
counts;
is $x, 8, 'also with ++';
my &nameless = sub { $_ = 5 };
nameless;
is $x, 8, 'an anonymous sub';
class B { method m { $_ = 1; 3 } }
B.m;
is $x, 8, 'a method';
{ $_ = 6 }
is $x, 6, 'a block has none of its own';
my &block = { $_ = 5 };
block;
is $x, 5, 'nor has a block called without an argument';
my @a = 1, 2;
$_ := @a[0];
sets;
is-deeply @a, [1, 2], 'an element';
$_ = 7;
is-deeply @a, [7, 2], 'which the mainline still writes';

# Through `OUTER::`
answers '$_ = 8; sub f { $_ = 1; $OUTER::_ = 3 }; f; $_', 3;
answers '$_ = 8; for 3 { $OUTER::_ .= succ }; $_', 9;
