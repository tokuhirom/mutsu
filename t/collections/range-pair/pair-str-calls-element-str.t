use Test;

# `Pair.Str` is `$!key.Str ~ "\t" ~ $!value.Str`: an object key or value
# renders through its own `Str` (#21221), on every string path, and a quant
# hash's Pair element follows.

plan 15;

class E { method Str { "e-str" } }
class G { method gist { "g-gist" }; method Str { "g-str" } }

is (E.new => 1).Str, "e-str\t1", 'an object key';
is (1 => E.new).Str, "1\te-str", 'an object value';
is (a => E.new).Str, "a\te-str", 'a string key with an object value';
is ~(E.new => 2), "e-str\t2", 'prefix ~';
is "{E.new => 3}", "e-str\t3", 'interpolation';
ok (E.new => 1) eq "e-str\t1", 'infix eq';
is (a => [E.new, 1]).Str, "a\te-str 1", 'an object inside a list value';
is (E.new => 1, 2).Str, "e-str\t1 2", 'a Pair element of a list';
is (a => 1).Str, "a\t1", 'a plain Pair is unchanged';
is set(E.new => 1).Str, "e-str\t1", 'a Set element calls the Pair\'s Str';
is set(G.new => 1).Str, "g-str\t1", 'Setty.Str uses the element\'s Str, not gist';
is set(G.new => 1).gist, 'Set(g-gist => 1)', 'a quant hash gist uses the element gist';
is (G.new => 1).gist, 'g-gist => 1', 'Pair.gist is unchanged';
is (a => b => E.new).Str, "a\tb\te-str", 'a Pair chain renders every link';

my $c = 1;
for ^3 { $c = E.new => $c }
my $r = try $c.Str;
ok !$r.defined && $!.message ~~ /'Too deep recursion'/,
    'a cyclic Pair holding an object raises a catchable error';
