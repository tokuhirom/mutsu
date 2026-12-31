use Test;

# A statement sinks its value, but not what a variable or an element holds: a
# Failure in it stays unthrown, a lazy Seq unread.

plan 17;

sub failing { Failure.new("x") }

{
    my $v;
    lives-ok { 1 && ($v = failing); 1 }, 'the right side of &&';
    lives-ok { 0 || ($v = failing); 1 }, '... of ||';
    lives-ok { Nil // ($v = failing); 1 }, '... of //';
    lives-ok { 1 and $v = failing; 1 }, '... of and';
    lives-ok { ($v = failing); 1 }, 'in parentheses';
    lives-ok { do { $v = failing }; 1 }, 'in a do block';
    lives-ok { 1 && do { $v = failing }; 1 }, 'in a do block behind &&';
    lives-ok { 1 ?? ($v = failing) !! 2; 1 }, 'a choice';
    lives-ok { for 1 { 1 && ($v = failing) }; 1 }, 'the end of a loop body';
    lives-ok { 1 && (my $w = failing); 1 }, 'a declaration';
    lives-ok { 1 && $v; 1 }, 'a variable that is read';
    my @a;
    lives-ok { 1 && (@a[0] = failing); 1 }, 'an element';
    lives-ok { @a[0]; 1 }, 'an element that is read';
    .so for $v, @a[0];
}
{
    my $n = 0;
    my $v;
    1 && ($v = (^3).map({ $n++ }));
    is $n, 0, 'a Seq is not read';
}

dies-ok { 1 && failing; 1 }, 'the Failure of a call is thrown';
dies-ok { my $v; 1 andthen ($v = failing); 1 }, 'andthen hands on the value';
{
    my $sunk = 0;
    my class S { method sink { $sunk++ } }
    my $v;
    1 && ($v = S.new);
    1 && S.new;
    is $sunk, 1, 'only an object that no variable holds is sunk';
}
