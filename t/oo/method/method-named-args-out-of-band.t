use Test;

# A method call's literal named arguments (`key => "lit"`, `:key(1 + 2)`,
# `key => "s$x"`) travel out-of-band: the site compiles only the value and
# builds the named Pair itself. Every callee must still see exactly the named
# arguments the in-band Pairs gave it.

plan 14;

class Dog {
    has $.name;
    has $.legs;
    has $.breed;
}

my $i = 7;
my $d = Dog.new(name => "Rex", legs => $i * 2, breed => "Lab-$i");
is $d.name, "Rex", 'literal named value reaches the default constructor';
is $d.legs, 14, 'infix named value reaches the default constructor';
is $d.breed, "Lab-7", 'interpolated named value reaches the default constructor';

class C {
    method slurp(*%h) { %h.sort.map({ .key ~ "=" ~ .value }).join(",") }
    method mixed($a, :$k, *@rest) { "$a|$k|{@rest.join(',')}" }
    method cap(|c) { c.hash.sort.map({ .key ~ "=" ~ .value }).join(",") ~ ";" ~ c.list.elems }
    method pos(*@p) { @p.map({ .^name }).join(",") }
    method named-pair(Pair :$p) { $p.^name }
    method rw-attempt(:$x) { $x }
}

my $c = C.new;
is $c.slurp(a => 1, b => 2 + 3, c => "s$i"), "a=1,b=5,c=s7", 'named slurpy receives the Pairs';
is $c.mixed(1, k => "v", 2, 3), "1|v|2,3", 'out-of-band named value amid positionals';
is $c.mixed(1, 2, k => 10 div 3), "1|3|2", 'named value after positionals';
is $c.cap(x => 1, 2, y => 3 ~ 4), "x=1,y=34;1", 'a capture sees the named arguments as named';
is $c.pos(1, 2), "Int,Int", 'positionals stay positional';
is $c.named-pair(p => (a => 1)), "Pair", 'a literal Pair value stays the value';
is $c.rw-attempt(x => 5), 5, 'a named value binds by key';

# A data Pair argument (a positional) is not a named argument.
is $c.pos("k" => 1), "Pair", 'a string-keyed fat arrow with quoted key is positional';
my $p = (z => 9);
is $c.pos($p), "Pair", 'a Pair in a variable is positional';

# Repeated keys: the last one wins, as for in-band Pairs.
is $c.rw-attempt(x => 1, x => 2 + 2), 4, 'the last of two same-keyed named arguments wins';

# A loop exercising the same site many times keeps the keys intact.
my $sum = 0;
$sum += Dog.new(name => "R", legs => $_ + 1).legs for ^100;
is $sum, 5050, 'a site reused in a loop builds fresh named arguments';
