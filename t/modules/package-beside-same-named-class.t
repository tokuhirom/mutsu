use Test;

# A `my package P` is not the `my class P` that another block declared: a call
# of `P::get()` means the package's sub (#24383).

plan 8;

{
    my $x = 5;
    my class P { our sub get { $x } }
    is P::get(), 5, 'the sub of a class';
}
{
    my $x = 7;
    my package P { our sub get { $x } }
    is P::get(), 7, 'the sub of a package that another block names as its class';
}
{
    my $x = 8;
    my module P { our sub get { $x++ } }
    is P::get(), 8, '... and of a module';
    is $x, 9, '... which writes its own variable';
}
{
    my grammar Q { our sub name { 'grammar' } }
    is Q::name(), 'grammar', 'a grammar';
}
{
    my package Q { our sub name { 'package' } }
    is Q::name(), 'package', '... and a package';
}
{
    class R { our sub name { 'class' } }
    { my package R { our sub name { 'package' } }; is R::name(), 'package', 'a package inside the scope of an `our` class' }
}

EVAL 'my $x = 5; my class P { our sub set { $x = -1 } }; P::set()';
is EVAL('my $x = 7; my package P { our sub set { $x = -1 } }; P::set(); $x'), -1, 'in two EVALs';
