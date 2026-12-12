use Test;

# The methods comparison operators call on objects run through the compiled
# method resolver (#20195): `.Numeric` for `==` on two objects, the
# `min`/`max`/`excludes-*` of an `is Range` instance, `.raku` for `eqv` of
# instances, and a user `ACCEPTS` for smartmatch -- multi, inherited and
# role-supplied candidates included.

plan 10;

class Money {
    has $.cents;
    multi method Numeric(Money:D:) { $!cents / 100 }
}
class Euro is Money { }
ok Euro.new(cents => 150) == Euro.new(cents => 150), '== numifies two objects through an inherited multi Numeric';
nok Euro.new(cents => 150) == Euro.new(cents => 151), 'and tells unequal ones apart';
ok Money.new(cents => 100) != Euro.new(cents => 200), '!= takes the same path';

class Window is Range {
    method min { 2 }
    method max { 5 }
    method excludes-min { False }
    method excludes-max { True }
}
my $w = Window.new(0, 10);
is $w cmp (2..^5), Same, 'cmp reads an is Range instance through its own bounds';
is $w cmp (2..5), Less, 'and its own excludes-max';

class Pt { has $.x; method raku { "Pt({$!x})" } }
class Pt3 is Pt { }
ok Pt3.new(x => 1) eqv Pt3.new(x => 1), 'eqv of instances renders through an inherited raku';

role Even {
    multi method ACCEPTS(Int $n) { $n %% 2 }
    multi method ACCEPTS(Str $s) { $s.chars %% 2 }
}
class Evens does Even { }
my $e = Evens.new;
ok 4 ~~ $e, 'a role multi ACCEPTS picks the Int candidate';
nok 3 ~~ $e, 'and rejects';
ok 'ab' ~~ $e, 'the Str candidate';

class Picky { method ACCEPTS($x) { $x eq 'yes' } }
is (<yes no yes>.grep(Picky.new)).elems, 2, 'grep smartmatches through a user ACCEPTS';
