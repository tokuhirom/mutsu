use Test;

# `[ ]` numifies a string subscript: a write addresses the element its Int
# names, and a string that is no number is refused, never a key (#23434).

plan 43;

my @x;
@x["1.5"] = 1;
is-deeply @x, [Any, 1], 'a fraction';
@x["1/2"] = 5;
is-deeply @x, [5, 1], 'a ratio';
@x[" 1 "] = 2;
is-deeply @x, [5, 2], 'surrounding space';
@x[""] = 6;
is-deeply @x, [6, 2], 'an empty string is 0';
my $k = "1.5";
@x[$k] = 7;
is-deeply @x, [6, 7], 'in a variable';
@x["0", "2.5"] = 8, 9;
is-deeply @x, [8, 7, 9], 'in a slice';
@x["1.2"]++;
@x["1.2"] += 2;
is-deeply @x, [8, 10, 9], '++ and +=';
@x["3.1"] //= 4;
is @x[3], 4, '//=';
@x["4.1"].push(3);
is-deeply @x[4], [3], 'push';
@x["0.9"] := 3;
is @x[0], 3, 'a bind';
is @x["1.2"]:exists, True, ':exists';
@x["1.2"]:delete;
is-deeply @x[1], Any, ':delete';

my Int @typed;
@typed["1.5"] = 1;
is-deeply @typed[1], 1, 'a typed array';
my int @native;
@native["1.5"] = 1;
is @native[1], 1, 'a native array';
my @shaped[3];
@shaped["1.5"] = 1;
is @shaped[1], 1, 'a shaped array';
my $viv;
$viv["1.7"] = 5;
is-deeply $viv, $[Any, 5], 'a scalar becomes an array';
my $buf = buf8.new(1, 2, 3);
$buf["1.5"] = 9;
is-deeply $buf, buf8.new(1, 9, 3), 'a buffer';

my class Pos {
    has @.got;
    method AT-POS($i) { @!got.push: $i; 5 }
    method ASSIGN-POS($i, $v) { @!got.push: $i }
}
my $pos = Pos.new;
$pos["1.5"] = 3;
is-deeply $pos.got, [1], 'ASSIGN-POS is given an Int';

sub refused(&code, $what) {
    throws-like &code, X::Str::Numeric, $what;
}
my %h;
my $any;
my @a;
refused { @a["b"] = 1 }, 'an array';
refused { @a["b"]++ }, '++';
refused { @a["b"] += 1 }, '+=';
refused { @a["b"].push(1) }, 'push';
refused { @a["b", "2"] = 1, 2 }, 'a slice';
refused { @a["b"]["2"] = 1 }, 'the first of two subscripts';
refused { @a[0]["b"] = 1 }, 'the second of two subscripts';
refused { my $r = @a["b"]:exists }, ':exists';
refused { %h["a"] = 1 }, 'a hash';
refused { %h<x>["a"] = 1 }, 'a new element of a hash';
refused { %h<x>["a"]<b> = 1 }, 'in the middle of a chain';
refused { $any["b"] = 1 }, 'an undefined scalar';
is %h<a>:exists, False, 'nothing is stored in the hash';

my %keys;
%keys{"1.5"} = 1;
%keys<b>{"2.5"} = 2;
is-deeply %keys, %("1.5" => 1, b => %("2.5" => 2)), 'a key is not numified';
my class Keys { has %.h; method AT-POS($i) is rw { %!h{$i} } }
my $keys = Keys.new;
dies-ok { $keys["a"] = 3 }, 'an object with AT-POS';
is $keys.h.elems, 0, 'and nothing is stored';

# A single subscript is reported as it was written, one of a slice as its Int.
{
    my @x = 1, 2, 3;
    is-deeply (@x["1.5"]:kv), ("1.5", 2), ':kv of a string';
    is-deeply (@x[1.5]:kv), (1.5, 2), ':kv of a Rat';
    is-deeply (@x[1.5]:exists:kv), (1.5, True), ':exists:kv of a Rat';
    is-deeply (@x["1.5"]:exists:p), ("1.5" => True), ':exists:p of a string';
    is-deeply (@x["1.5", 0]:kv), (1, 2, 0, 1), ':kv of a slice';
    is-deeply (@x[1.5]:delete:p), (1.5 => 2), ':delete:p of a Rat';
}

# A `{ }` subscript stays a key where the element is written by a routine.
{
    my %h = a => 1, b => 2;
    cas(%h<a>, 1, 7);
    is %h<a>, 7, 'cas of a key';
    undefine %h<b>;
    nok %h<b>.defined, 'undefine of a key';
    my $h = { a => 1 };
    cas($h{'a'}, 1, 7);
    is $h<a>, 7, 'cas of a key of a scalar';
}
