use Test;

# `CompUnit::Repository::Distribution.new($dist)` wraps any distribution
# object, a class of the program's own included: its meta is the wrapped
# distribution's, `content` is delegated to it, and `.id` is the SHA-1 of its
# `.Str`. Checked against rakudo.

plan 7;

my $hash-dist = Distribution::Hash.new(
    { name => 'Foo', ver => '1.0', auth => 'me', provides => {} },
    :prefix('/tmp'.IO),
);
my $wrapped = CompUnit::Repository::Distribution.new($hash-dist);
is $wrapped.Str, 'Foo:ver<1.0>:auth<me>:api<>', '.Str names the distribution';
is $wrapped.id, 'C875D0F0C0D4B1C1CBD859D0CC76E91099420BE6', '.id is the SHA-1 of .Str';
ok $wrapped.dist === $hash-dist, '.dist is the wrapped distribution';

class MyDist does Distribution {
    method meta { %( name => 'Bar', ver => '2', auth => 'zef:x' ) }
    method content($address) { "content of $address" }
}
my $own = CompUnit::Repository::Distribution.new(MyDist.new);
is $own.meta<name>, 'Bar', 'the meta is the wrapped distribution\'s';
is $own.content('lib/Bar.rakumod'), 'content of lib/Bar.rakumod', 'content is delegated';
is $own.Str, 'Bar:ver<2>:auth<zef:x>:api<>', '.Str from that meta';
is $own.id.chars, 40, 'and an id';
