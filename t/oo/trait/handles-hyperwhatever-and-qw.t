use Test;

# `handles **` (HyperWhatever) and `handles qw<...>` (found by the REA-only
# ecosystem sweep: Inline::Lua, GPGME, Do123).

plan 4;

class Target {
    method foo { 'foo' }
    method a   { 'A' }
    method b   { 'B' }
}

class AllOfIt { has $.t handles ** = Target.new }
is AllOfIt.new.foo, 'foo', 'handles ** forwards unknown methods';

class Words {
    has $.t handles qw<a b> = Target.new;
}
is Words.new.a ~ Words.new.b, 'AB', 'handles qw<...>';

class Spread {
    has $.t handles
        qw<
            a b
        > = Target.new;
}
is Spread.new.b, 'B', 'handles qw<...> across lines';
nok Spread.can('foo'), 'only the listed methods are delegated';
