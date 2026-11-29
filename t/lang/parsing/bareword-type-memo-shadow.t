use Test;

# A bareword type name is served from its site memo while no env shadows the
# name (ADR-0121 D3). Whether some env may shadow it is read from a per-name
# latch (ADR-19638): these pin the answers on both sides of the latch.

plan 14;

class Dog { method kind { 'dog' } }
class Cat { method kind { 'cat' } }
class Owl { method kind { 'owl' } }

# A name never bound to anything but its own type object: memo hits.
{
    my @seen;
    for ^5 { @seen.push: Dog.kind }
    is @seen.join(','), 'dog,dog,dog,dog,dog', 'repeated bareword reads hit the memo';
}

# A routine's bareword is lexical: a caller's shadowing binding does not reach it.
sub owl-kind { Owl.kind }
is owl-kind(), 'owl', 'routine resolves its bareword before any shadow';
{
    my \Owl = class { method kind { 'impostor' } };
    is Owl.kind, 'impostor', 'a sigilless binding shadows the type in its own scope';
    is owl-kind(), 'owl', 'the caller\'s shadow does not reach the routine\'s bareword';
}
is owl-kind(), 'owl', 'after the shadowing block the routine still sees the type';

# A shadow introduced by EVAL is seen by EVAL's own code only.
is EVAL('my \Cat = class { method kind { "evaled" } }; Cat.kind'), 'evaled',
    'EVAL-declared sigilless term shadows the type inside the EVAL';
is Cat.kind, 'cat', 'the EVAL shadow does not leak out';

# A closure sees the binding of its own scope. (A closure created before a
# later `my \Dog` of the same block is #19642.)
{
    my &before = { Dog.kind };
    is before(), 'dog', 'closure over the type';
}
{
    my \Dog = class { method kind { 'puppy' } };
    my &after = { Dog.kind };
    is after(), 'puppy', 'closure over the shadow';
}

# The memo is taken first, then the name is rebound lexically around the
# same site: the site keeps answering its own lexical binding.
sub cat-kind { Cat.kind }
is (^3).map({ cat-kind() }).join(','), 'cat,cat,cat', 'memo taken';
is EVAL('my \\Cat = class { method kind { "evaled" } }; cat-kind()'), 'cat',
    'an EVAL rebinding the name after the memo does not reach the site';
{
    my \Cat = class { method kind { 'kitten' } };
    is (Cat.kind, cat-kind()).join(','), 'kitten,cat',
        'a block rebinding the name after the memo: its own site and the routine\'s';
}

# Other threads read the same memo.
{
    my @p = (^4).map: { start { (^50).map({ Dog.kind }).unique.join } };
    is await(@p).join(','), 'dog,dog,dog,dog', 'threads read the type through the memo';
}

# A `constant` of the same spelling is a term that shadows the type.
{
    my constant Cat = 'meow';
    is Cat, 'meow', 'a constant term shadows the type name';
}
