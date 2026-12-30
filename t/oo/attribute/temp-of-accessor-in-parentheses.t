use Test;

# #25726: `temp` of an accessor as the target of an assignment, and binding.

plan 6;

my class O { has $.x is rw = 1; has @.a = 1, 2 }
my $o = O.new;
{
    (temp $o.x) = 3;
    is $o.x, 3, '(temp $o.x) = 3 assigns';
}
is $o.x, 1, '... and is undone at the end of the block';
{
    (temp $o.x)++;
    is $o.x, 2, '(temp $o.x)++';
}
is $o.x, 1, '... undone';

for <temp let> -> $word {
    throws-like "my \$x = 1; \{ $word \$x := 5 }", X::Comp, "$word does not take a binding",
        message => /'Cannot use bind operator with this left-hand side'/;
}
