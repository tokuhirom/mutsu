use Test;

# `where` needs no whitespace before a following `{` or `(`: the grammar
# reads `<.ws> 'where' <.ws>`, and `<.ws>` matches zero width before a
# non-identifier character (XML::XPath's Types.pm6 writes `where{...}`).

plan 9;

subset Op of Str where{$_ eq <a b>.any};
ok 'a' ~~ Op, 'subset where{...} accepts';
nok 'c' ~~ Op, 'subset where{...} rejects';

subset Big where(* > 10);
ok 11 ~~ Big, 'subset where(...) accepts';
nok 3 ~~ Big, 'subset where(...) rejects';

sub f($x where{$_ > 0}) { "f $x" }
is f(1), 'f 1', 'parameter where{...}';

my $y where{$_ > 0} = 3;
is $y, 3, 'variable where{...}';

class C { has $.a where{$_ > 0} }
is C.new(a => 2).a, 2, 'attribute where{...}';

is (-> $z where{$_ == 1} { "p$z" })(1), 'p1', 'pointy parameter where{...}';

ok 5 ~~ (subset :: of Int where{$_ > 4}), 'inline subset term where{...}';
