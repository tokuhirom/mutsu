use Test;

# A token, rule or regex reads the variables of the scope it is declared in,
# also when the block that starts the match has variables of the same names
# (#24629).

plan 22;

my $b = 7;
my @w = <a b>;
my $kebab-name = 7;
my $n = 1;

grammar Interpolates { token TOP { $b } }
grammar Quoted { token TOP { "$b" } }
grammar Array { token TOP { @w } }
grammar Asserts { token TOP { . <?{ $b == 7 }> } }
grammar Kebab { token TOP { . <?{ $kebab-name == 7 }> } }
grammar Makes { token TOP { . { make $b } } }
grammar Writes { token TOP { . { $n++ } } }
grammar Passes { token TOP { <x($b)> }; token x($v) { $v } }
grammar Own { my $b = 3; token TOP { $b } }
grammar Declares { token TOP { :my $b = 5; <x> $b }; token x { $b } }
role R { token t { $b } }
grammar Composes does R { token TOP { <t> } }

sub in-sub { my grammar G { token TOP { $b } }; G }
sub makes { my grammar G { token TOP { . { make $b } } }; G }
sub writes { my grammar G { token TOP { . { $n++ } } }; G }
sub own { my grammar G { my $b = 3; token TOP { $b } }; G }
sub role-in { my role R { token t { $b } }; my grammar G does R { token TOP { <t> } }; G }
sub token-in { my token t { $b }; &t }
sub recursive($b) { my grammar G { token TOP { $b } }; $b > 1 ?? recursive($b - 1) !! G }

{
    my $b = 8;
    my @w = <c d>;
    my $kebab-name = 8;
    my $n = 10;
    my $v = 9;

    ok Interpolates.parse('7'), 'an interpolated scalar';
    nok Interpolates.parse('8'), "not the calling block's";
    ok Quoted.parse('7'), 'a string';
    ok Array.parse('b'), 'an array';
    ok Asserts.parse('x'), 'an assertion';
    ok Kebab.parse('x'), 'a kebab-case name';
    is Makes.parse('x').made, 7, 'a code block';
    ok Passes.parse('7'), 'an argument, and a parameter of the rule called';
    ok Own.parse('3'), "a variable of the grammar's own body";
    ok Declares.parse('75'), 'a variable that the calling rule declares is its own';
    ok Composes.parse('7'), 'a token of a role';

    ok in-sub().parse('7'), 'a grammar of the called sub';
    is makes().parse('x').made, 7, 'a code block of it';
    ok own().parse('3'), "a variable of that grammar's own body";
    ok role-in().parse('7'), 'a role of the called sub';
    my $token = token-in;
    ok '7' ~~ $token, 'a token of the called sub';
    ok recursive(3).parse('1'), "the sub's parameter";

    Writes.parse('x');
    is $n, 10, "a write leaves the calling block's variable alone";
    writes().parse('x');
    is $n, 10, 'the same from a grammar of a sub';
}

is $n, 3, 'the writes reach the variable of the scope';

{
    my $temporized = 1;
    my @seen;
    my grammar G { token TOP { :temp $temporized = 5; <x> }; token x { . { @seen.push($temporized) } } }
    G.parse('a');
    is @seen, [5], 'a :temp of the calling rule is seen by the one it calls';
    is $temporized, 1, 'and undone after it';
}
