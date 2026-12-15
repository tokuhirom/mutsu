use Test;

plan 8;

# `.^lookup` walks the MRO for generated accessors too: a parent's
# `has $.name` is found from a subclass (GraphQL resolves fields this way).
class T { has Str $.name; has $.v is rw }
class O is T { }
class Q is O { method v { 'meth' } }
class R is Q { has $.v }

my $o = O.new(:name<User>);
ok $o.^lookup('name').defined, 'inherited accessor is found';
is $o.^lookup('name').signature.raku, ':(T:D $:: *%_)', 'it is the declaring class accessor';
is $o.^lookup('name')($o), 'User', 'calling it reads the attribute';
ok O.^find_method('name').defined, '.^find_method finds it too';
ok O.^lookup('v').rw, 'an is rw accessor stays rw';
is R.^lookup('v').package.^name, 'R', 'own accessor wins over an ancestor method';
is Q.^lookup('v').package.^name, 'Q', 'a nearer method wins over an ancestor accessor';
nok O.^lookup('nope').defined, 'an unknown name is still not found';
