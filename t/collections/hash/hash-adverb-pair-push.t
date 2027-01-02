use Test;

# `%h{$k}:p` and the push of a pair onto a hash skip the general path when the
# hash is plain. Each routine runs often enough to be compiled.
plan 22;

class Tree {
    has %!children;
    has %.kids;
    method add($k, $v)  { %!children.push: ($k => $v) }
    method read($k)     { %!children{$k}:p }
    method copy($k, %to) { %to.push: %!children{$k}:p }
    method kid($k)      { %!children{$k}:v }
    method both($k)     { %!children{$k}:kv }
    method key($k)      { %!children{$k}:k }
    method all          { %!children }
}

my $t = Tree.new;
$t.add("a", 1);
$t.add("b", [1, 2]);
my ($p, $v, $kv, $k, $none, %to);
for ^400 {
    $p = $t.read("a"); $v = $t.kid("a"); $kv = $t.both("b"); $k = $t.key("a");
    $none = $t.read("zz");
    %to = ();
    $t.copy("a", %to);
}
is-deeply $p, (:a(1)), ':p of a present key';
is $v, 1, ':v of a present key';
is-deeply $kv.list, ("b", [1, 2]), ':kv of a present key';
is $k, "a", ':k of a present key';
is $none.elems, 0, ':p of a missing key is empty';
is-deeply %to, %(a => 1), 'the pair of the adverb is pushed';
$t.copy("zz", %to);
is-deeply %to, %(a => 1), 'a missing key pushes nothing';
$t.copy("a", %to);
is-deeply %to, %(a => [1, 1]), 'a second push of a key makes an array';

my %h = a => 1, b => 2;
(%h<a>:p).value = 9;
is %h<a>, 9, 'the value of :p is the element';
(%h<b>:kv)[1] = 8;
is %h<b>, 8, 'the value of :kv is the element';
my $copied = %h<a>:v;
%h<a> = 10;
is $copied, 9, ':v is the value';

{
    my $held = %h<a>:p;
    %h<a> = 11;
    is $held.value, 11, 'a held :p sees a later store';
}

my %typed of Int = a => 1;
dies-ok { %typed.push: (b => "x") }, 'a pushed value is checked against the type of the hash';
is %typed.elems, 1, '... and nothing is stored';

my %obj{Int} = 1 => "one";
is-deeply (%obj{1}:p), (1 => "one"), ':p of an object hash keeps the key';

my %def is default(5);
is (%def<q>:p).elems, 0, ':p of a missing key does not ask the default';

my %n;
%n.push: (a => Nil);
ok %n<a>:exists, 'a pushed Nil makes an entry';
%n.push: (1 => 2);
is %n<1>, 2, 'a key that is no Str';
my $x = 1;
%n.push: (c => $x);
$x = 2;
is %n<c>, 1, 'the pushed value is a copy';

sub outer { my %c = a => 1; my &f = { %c{$^k}:p }; f("a") for ^300; f("a") }
is-deeply outer(), (:a(1)), 'a hash that a closure took along';

my %shared;
my $l = Lock.new;
await (^4).map: -> $n { start { for ^50 { $l.protect: { %shared.push: ("$n-$_" => $_) } } } };
is %shared.elems, 200, 'pushes from several threads';
is (%shared<3-49>:p).value, 49, ':p after the threads';
