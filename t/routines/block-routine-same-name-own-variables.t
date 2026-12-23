use Test;

# A program that mentions `CALLER::OUTER::` runs a block-declared sub with its
# declaring scope's view. Each same-named sub has the view of its own block.
plan 11;

sub peek { $CALLER::OUTER::zz }

my $i = 'outer';
{ sub foo { 1 }; is foo(), 1, 'a sub that reads no variable'; }
{ { my @other; } }
{
    my $i = 0;
    sub foo { $i++ }
    foo();
    is $i, 1, 'a later block\'s sub of the name writes its own variable';
    my &f = &foo;
    f();
    is $i, 2, 'and so does its code object';
}
{
    my $i = 10;
    sub foo($?) { ^2 .map: { $i++ } }
    for 1 { .&foo() }
    is $i, 12, 'a closure in the sub writes the block\'s variable';
}
is $i, 'outer', 'the outer variable of the name is left alone';

my $n = 10;
{ sub same { $n++ }; same(); is $n, 11, 'a sub over the outer variable'; }
{ my $n = 20; sub same { $n++ }; same(); is $n, 21, 'the same body over a block\'s own variable'; }

{
    my $i = 20;
    sub step { $i++ }
    step();
    { my $i = 40; sub step { $i += 2 }; step(); is $i, 42, 'a nested block\'s sub has its own variable'; }
    step();
    is $i, 22, 'and the outer sub keeps its variable after that block';
}

{
    my $i = 20;
    sub twin { $i++ }
    twin();
    { my $i = 40; sub twin { $i++ }; twin(); is $i, 41, 'a nested block\'s sub with the same body has its own variable'; }
    twin();
    is $i, 22, 'and the outer one keeps its variable after that block';
}
