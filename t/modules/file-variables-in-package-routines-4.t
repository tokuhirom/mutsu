use Test;

# A routine of a module reads the variables of the file, not those of the block
# that calls it (#25924). Each block below is a program of its own.

my @got;
sub out(|c) { @got.push: c.list.map(*.gist).join }
plan 1;

our $z = 3; module R1 { our sub g { $z } }; { my $z = 600; out R1::g }; $z = 5; { my $z = 600; out R1::g }

is-deeply @got, [
    '3',
    '5',
];
