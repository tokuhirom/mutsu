use Test;

# A `Seq.new($iterator)` whose iterator is lazy (`is-lazy` is true): the
# methods that need every element raise X::Cannot::Lazy instead of pulling
# forever, and those that stay lazy answer (ADR-21132 D3). Outputs measured
# against rakudo 2026.11.

my class Endless does Iterator {
    has $.n = 0;
    method pull-one { $!n++ }
    method is-lazy { True }
}

sub endless { Seq.new(Endless.new) }

my @refused = <elems sort reverse sum minmax pick Set tail Numeric>;
plan @refused + 9;

for @refused -> $method {
    throws-like { endless()."$method"() }, X::Cannot::Lazy,
        "Seq.new(lazy iterator).$method refuses";
}

is endless().List.head(3), (0, 1, 2), '.List stays lazy';
is endless().Array.head(3), (0, 1, 2), '.Array stays lazy';
is endless().list.head(3), (0, 1, 2), '.list stays lazy';
is endless().Str, '...', '.Str of an infinite Seq';
is endless().join(','), '...', '.join of an infinite Seq';
ok endless().raku.starts-with('(0, 1, 2, 3'), '.raku renders a prefix';
ok endless().raku.ends-with('...).lazy.Seq'), '... marked lazy';
is endless().head(2), (0, 1), '.head pulls a prefix';

my $it = Endless.new;
ok Seq.new($it).iterator === $it, '.iterator hands out the iterator itself';
