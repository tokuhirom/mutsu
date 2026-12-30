use Test;

plan 9;

my int @i = 1, 2;
is @i.^mro.map(*.^name).join(' '), 'array[int] array Cool Any Mu', '.^mro of my int @a';
is @i.^parents.map(*.^name).join(' '), 'array', '.^parents';
is @i.^parents(:all).map(*.^name).join(' '), 'array Cool Any Mu', '.^parents(:all)';
my num @n;
is @n.^mro.map(*.^name).join(' '), 'array[num] array Cool Any Mu', '.^mro of an empty my num @a';

is-deeply :(::T $a).params[0].type, Mu, 'a type capture in a signature literal';
is-deeply (-> ::T $a { }).signature.params[0].type, Mu, 'a type capture of a pointy block';
sub f(::T $a) { }
is-deeply &f.signature.params[0].type, Any, 'a type capture of a routine';

'ab' ~~ /ab { make (1, 2).map(* + 1) }/;
is [$/].raku, '[Match.new(:orig("ab"), :from(0), :pos(2), :made((2, 3).Seq))]',
    '.raku of a list shows what make left in a Match';
'ab' ~~ /ab { make (1, 2).map(* + 1) }/;
is (a => $/).raku, ':a(Match.new(:orig("ab"), :from(0), :pos(2), :made((2, 3).Seq)))',
    '.raku of a Pair';
