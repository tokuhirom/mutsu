use v6;
use Test;

# The parameter traits `is item` and `is onearg` (#24584).

plan 18;

is :(@a is item).raku, ':(@a is item)', 'is item in .raku';
is :(@a is item).gist, '(@a is item)', 'in .gist';
is :(@a is item is copy).raku, ':(@a is copy is item)', 'after is copy';
is :(Int @a is item, :%b! is item).raku, ':(Int @a is item, :%b! is item)', 'with a type and a name';
is :(@a is item).params[0].raku, '@a is item', 'in the .raku of the parameter';
ok :(@a is item).params[0].is-item, '.is-item';
nok :(@a).params[0].is-item, '.is-item without it';
nok :(@a is item) eqv :(@a), 'eqv tells it';
ok :(@a is item) ~~ :(@a), 'a plain signature takes an itemized one';
nok :(@a) ~~ :(@a is item), 'not the other way round';

for '$a' => 'sub f($a is item) { }',
    '&a' => 'class { method m(&a is item) { } }',
    '$b' => 'my $f = -> @a is item, $b is item { }',
    '$c' => 'my ($c is item, $d) := (1, 2)' -> (:key($name), :value($code)) {
    throws-like $code, X::Comp::Trait::Invalid, "refused on $name",
        type => 'is', subtype => 'item', name => $name,
        reason => "only '@' or '%' sigiled parameters can be constrained to itemized arguments";
}

{
    my (@a is item, $b) := ([1, 2], 3);
    is-deeply @a, [1, 2], 'in a declarator list';
}

{
    sub f(+a is onearg) { a.elems }
    is f((1, 2, 3)), 3, '+a is onearg';
    is &f.signature.raku, ':(+a)', 'which shows as +a';
    ok &f.signature.params[0].onearg, '.onearg';
}
