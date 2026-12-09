use Test;

# A Stash answers .keys, .values and .AT-KEY through its own methods on every
# call route: a direct call, a dynamic name and a stash held in a variable.

package Foo { our $x = 1; our sub bar { 2 }; class Baz {} }

is Foo::.keys.sort.join(','), '$x,&bar,Baz', 'direct .keys';
is Foo::.values.elems, 3, 'direct .values';
is Foo::.AT-KEY('$x'), 1, 'direct .AT-KEY of a variable';
is Foo::.AT-KEY('Baz').^name, 'Foo::Baz', 'direct .AT-KEY of a class';
is Foo::.AT-KEY('&bar')(), 2, 'direct .AT-KEY of a sub';

my $s = Foo::;
is $s.keys.sort.join(','), '$x,&bar,Baz', '.keys on a stash in a variable';
is $s.AT-KEY('&bar')(), 2, '.AT-KEY on a stash in a variable';

for <keys values> -> $m {
    is $s."$m"().elems, 3, "dynamic .$m";
}
is $s."AT-KEY"('$x'), 1, 'dynamic .AT-KEY';

is GLOBAL::.keys.grep('Foo').elems, 1, 'GLOBAL:: .keys finds the package';

done-testing;
