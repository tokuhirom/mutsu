use Test;

# `push`/`append`/`unshift`/`prepend` on a method call that is not an
# attribute accessor push into what the method returns (#20445).

plan 12;

"a" ~~ /a/;
make [7];
is-deeply push($/.made, 9), [7, 9], 'push($/.made, ...) returns the made array';
is-deeply $/.made, [7, 9], 'and pushed into it';
append $/.made, 10, 11;
is-deeply $/.made, [7, 9, 10, 11], 'append as a listop';

class Holder {
    has @!store = 1, 2;
    method items { @!store }
}
my $h = Holder.new;
unshift $h.items, 0;
is-deeply $h.items.List, (0, 1, 2), 'unshift into a computed method\'s array';
prepend $h.items, -2, -1;
is-deeply $h.items.List, (-2, -1, 0, 1, 2), 'prepend into it';

# The attribute-accessor form still writes into the attribute.
class Bag { has @.things }
my $b = Bag.new(things => [1]);
push $b.things, 2;
is-deeply $b.things.List, (1, 2), 'push through an attribute accessor';

grammar L {
    token TOP { <lexlist> }
    rule lexlist {<lex1=.lex>\h*\v<lexlist>|<lex2=.lex> }
    token lex { \w+ }
}
class LA {
    method TOP($/) { make $<lexlist>.made }
    method lexlist($/) {
        make $<lexlist> ?? append $<lexlist>.made, $<lex1>.made !! [$<lex2>.made];
    }
    method lex($/) { make ~$/ }
}
my $made = L.parse("a\nb\nc", actions => LA).made;
is-deeply $made, [<c b a>], 'an action appending to the inner made list';
is $made.elems, 3, 'every item';

class M { has @.a; method view { @!a } }
my $m = M.new(a => [1]);
push $m.view, 5;
is-deeply $m.a.List, (1, 5), 'a method returning the attribute array shares it';

# The accessor's invocant may itself be a method call's result (#21973, the
# shape of Intl::BCP47's `push @keys.tail.types, $tag`).
class K { has @.types; has %.h }
my @k = K.new;
push @k.tail.types, 1, 2;
unshift @k.first.types, 0;
is-deeply @k[0].types.List, (0, 1, 2), 'push/unshift through @k.tail / @k.first';
append @k.head.types, (3, 4);
is-deeply @k[0].types.List, (0, 1, 2, 3, 4), 'append through @k.head';
push @k.tail.h, (a => 1);
is-deeply @k[0].h, {a => 1}, 'push a pair into a hash attribute';
