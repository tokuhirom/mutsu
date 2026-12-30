use Test;

# Missing elements in a slice of several dimensions, and a Range that ends in a
# number class of the program.
# Each expected text is what Rakudo prints.

plan 4;

{
    my Int @a[1;2]; @a[0;0] = 1;
    is (@a[0;0,1].raku).join(' '), '(1, Int)', 'missing leaves of a typed array';
}

{
    my Int %h; %h<a> = 1;
    is (%h{"a";"b"}.raku).join(' '), '(Failure.new(exception => X::AdHoc.new(payload => "Type Int does not support associative indexing."), backtrace => Backtrace.new),)', 'missing leaves of a typed hash';
}

{
    my class R does Real { method Bridge { 2.5e0 } }; 
    throws-like { Int .. R.new }, X::Numeric::Uninitialized, 'the type object Int up to a number of the program';
}

{
    my class R does Real { method Bridge { 2.5e0 } }; 
    throws-like { R .. Int }, X::Numeric::Uninitialized, 'and the other way around';
}
