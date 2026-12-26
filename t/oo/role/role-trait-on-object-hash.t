use v6;
use Test;

# A custom `is` trait that mixes a role into an object hash (#24720).

plan 15;

role Plain { }
role Storing {
    has @.stored;
    method STORE(\to-store) { callsame; @!stored = self.keys; self }
}
multi sub trait_mod:<is>(Variable:D \v, :$plain!)   { trait_mod:<does>(v, Plain) }
multi sub trait_mod:<is>(Variable:D \v, :$storing!) { trait_mod:<does>(v, Storing) }

# The same trait on two variables.
my %one is plain = a => 1;
my %two is plain = b => 2;
is %one<a> + %two<b>, 3, 'one trait on two variables';

my %object{Any} is storing = a => 1;
is %object.elems, 1, 'the initializer is stored';
is-deeply %object.stored, ['a'], 'the keys STORE sees are the key objects';
ok %object<a>:exists, 'the key is found';

my %bound := %object;
ok %bound<a>:exists, 'through another name';
%bound{1} = 2;
is %object.elems, 2, 'a store through the other name';
ok %object<a>:exists, 'and binding left the key type alone';
is %object.keyof.^name, 'Any', 'as .keyof says';

for %object, 1 -> %item, $ {
    ok %item<a>:exists, 'as a loop variable';
    %item{$_} = 1 for ^5;
    is %item.elems, 6, 'stores through the loop variable';
}
is %object.elems, 6, 'reach the hash';

is (my %inline{Any} is storing = a => 1).elems, 1, 'a declaration used as a value';
ok %inline<a>:exists, 'keeps what it stored';
is (my %inline-plain{Any} is plain = a => 1).elems, 1, 'with a role without STORE';

my %later{Any} does Plain;
%later = a => 1, 2 => 3;
is-deeply %later.keys.sort(*.Str).list, (2, 'a'), 'a later assignment keeps the key objects';
