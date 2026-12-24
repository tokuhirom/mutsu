use Test;

# `$(...)`, `.item` and `$.attr` are items with a container of their own, so an
# `is rw` parameter takes them (#23360). Expected values are rakudo's.

plan 17;

sub rw($x is rw) { $x = 9; $x }
sub nm(:$x! is rw) { $x = 9; $x }

is rw($(5)), 9, '$(5)';
is rw($(5 + 1)), 9, '$(expression)';
is rw(($(5))), 9, 'in parentheses';
is nm(x => $(5)), 9, 'as a named argument';
is nm(:x($(5))), 9, 'as a colon pair';
is rw(5.item), 9, '.item';
is (-> $x is rw { $x = 9; $x })($(5)), 9, 'to a pointy block';
{
    my &f = &rw;
    is f($(5)), 9, 'through a code variable';
    class A { method m($x is rw) { $x = 9; $x } }
    is A.m($(5)), 9, 'to a method';
}
{
    my $x = 1;
    rw($($x));
    is $x, 9, '$($x) is the container of $x';
    $x = 1;
    rw($x.item);
    is $x, 9, 'so is $x.item';
}
throws-like { rw($[1, 2]) }, X::Parameter::RW, 'an itemized Array has no container';
throws-like { rw($(1, 2)) }, X::Parameter::RW, 'nor has an itemized List';
{
    multi mm($x is rw) { "rw" }
    multi mm($x) { "ro" }
    is mm($(5)) ~ mm(5) ~ mm($[1]), "rwroro", 'a multi picks its candidate by it';
}
class D {
    has $.ro = 1;
    method positional { rw($.ro) }
    method named { nm(x => $.ro) }
    method grouped { rw(($.ro)) }
}
is D.new.positional, 9, '$.attr';
is D.new.named, 9, '$.attr as a named argument';
is D.new.grouped, 9, '$.attr in parentheses';
