use Test;

# `bless` stores its named arguments before the first attribute initializer
# runs: a class initializer reads the attributes of its roles (#24428).

plan 11;

sub shown($value) { $value // "undef" }

role Pair-ish { has $.left; has $.right; method new($l, $r) { ::?CLASS.bless: :left($l), :right($r) } }
class Sum does Pair-ish { has $.op = "+"; has $.text = shown(self.left) ~ $!op ~ shown($!right) }
is Sum.new(1, 2).text, "1+2", 'through a role constructor that calls ::?CLASS.bless';

role One { has $.l }
class Own does One { has $.r = shown(self.l); method new($l) { self.bless: :$l } }
is Own.new("L").r, "L", 'through a constructor of the class';
class Bare does One { has $.r = shown(self.l) }
is Bare.bless(l => "L").r, "L", 'bless itself';
is Bare.new(l => "L").r, "L", 'new';
is Bare.bless.r, "undef", 'an attribute no argument gave is unset';
is Bare.bless(l => "L", r => "R").r, "R", 'an argument replaces the initializer';

role Many { has @.l; has %.h; has Int $.i = 4 }
class All does Many { has $.r = "{ @!l.elems } { self.h.elems } { shown(self.i) }" }
my $all = All.bless(l => [1, 2], h => { :1a }, i => 9);
is $all.r, "2 1 9", 'arrays, hashes and an attribute with an initializer';
is-deeply $all.l, [1, 2], 'the array itself';
is $all.i, 9, 'and the scalar';

my @order;
role Late { has $.b = do { @order.push("role"); 1 } }
class Early does Late { has $.a = do { @order.push("class"); 2 } }
Early.bless(b => 5);
is @order.join(","), "class", 'an initializer that an argument replaces does not run';
@order = ();
Early.bless;
is @order.elems, 2, 'both run without arguments';
