use lib 't/lib';
use Test;

# `is export` applies when the class is compiled, but the statements of the
# body of a class nested in code still run where the class is, once.

plan 5;

my @ran;
is @ran.join(' '), '', 'nothing ran yet';
{
    my class Exported is export { @ran.push('exported') }
    @ran.push('after');
}
is @ran.join(' '), 'exported after', 'a lexical exported class';

@ran = ();
{
    # The name of a core type.
    class Lock { @ran.push('lock') }
    is Lock.new.^name, 'Lock', 'the class itself is there';
}
is @ran.join(' '), 'lock', 'a class with the name of a core type';

{
    use InfixKinds;
    class Label does InfixKinds::Tagged { }
    is Label.new * Label.new, 'tagged', 'its role can come from a `use` beside it';
}
