use Test;

# A phaser without a block of its own declares in the block around it (#24959).
# The variable is there, unset, from the start of that block, and the phaser
# assigns it when it runs.

plan 19;

{
    my @seen;
    for 1..3 { FIRST my $a = 5; @seen.push: $a.raku }
    is @seen.join(' '), '5 Any Any', 'a scalar of a FIRST is made anew for each turn';
}
{
    my @seen;
    for 1..2 { FIRST my @a = 1, 2; @seen.push: @a.elems }
    is @seen.join(' '), '2 0', 'an array of a FIRST';
}
{
    my @seen;
    for 1..2 { FIRST my %h = a => 1; @seen.push: %h.elems }
    is @seen.join(' '), '1 0', 'a hash of a FIRST';
}
{
    my @seen;
    for 1..2 { FIRST my ($a, $b) = 3, 4; @seen.push: ($a, $b).raku }
    is @seen.join(' '), '(3, 4) (Any, Any)', 'a list of variables of a FIRST';
}
{
    my @seen;
    for 1..2 { my $a; FIRST { $a = 5 }; @seen.push: $a.raku }
    is @seen.join(' '), '5 Any', 'a FIRST block assigns a variable declared before it';
}
{
    my &c = { my $a; FIRST { $a = 5 }; $a };
    is c().raku, '5', 'and so in a closure';
}
is (1, 2).map({ my $a; FIRST { $a = 5 }; $a.raku }).join(' '), '5 Any', 'and in a map';
{
    my $seen;
    { my $a; FIRST { $a = 5 }; $seen = $a }
    is $seen, 5, 'and in a bare block';
}

sub post-true  { POST my $a = 5; 1 }
sub post-false { POST my $a = 0; 1 }
is post-true(), 1, 'a POST passes on the value it assigns';
throws-like { post-false() }, X::Phaser::PrePost, 'and fails on a false one';
sub post-if { $_ = 4; POST $_ == 5 if False; 1 }
throws-like { post-if() }, X::Phaser::PrePost, 'a POST whose statement did not run fails';

sub leaves { LEAVE my $a = 5; $a.raku }
is leaves(), 'Any', 'a variable of a LEAVE is unset in the body';

is EVAL('END my $end-a = 5; $end-a.raku'), 'Any', 'a variable of an END is unset in the unit';

throws-like 'my $a = 1; for 1..2 { my $b = $a; FIRST my $a = 1 }',
    X::Redeclaration::Outer, 'the declaration hides an outer variable the block has used';
lives-ok { EVAL 'my $a = 1; for 1..2 { my $b = $a; FIRST { my $a = 1 } }' },
    'one in the block of a phaser does not';

for <FIRST POST> -> $phaser {
    throws-like "for 1..2 \{ $phaser my (\$a, \$b) := (1, 2); 1 }", X::Comp::AdHoc,
        message => "Cannot bind a list of variables in a $phaser statement, only in a $phaser block",
        "$phaser refuses to bind a list of variables";
}
lives-ok { EVAL 'for 1..2 { FIRST { my ($a, $b) := (1, 2); 1 } }' }, 'a FIRST block may';
{
    my @seen;
    for 1..2 { FIRST sub f { 7 }; @seen.push: f() }
    is @seen.join(' '), '7 7', 'a sub of a FIRST';
}
