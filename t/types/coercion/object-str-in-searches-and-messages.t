use v6;
use Test;

# An object with a Str method given where a string is searched for, matched or
# made part of a message (#24785).

plan 37;

class C is Cool { method Str { "b" } }
class O { method Str { "b" } }
my $c = C.new;
my $o = O.new;

ok "abc".contains($c), '.contains';
is "abc".index($c), 1, '.index';
is "abcb".rindex($c), 3, '.rindex';
is-deeply "abcb".indices($c), (1, 3), '.indices';
ok "bc".starts-with($c), '.starts-with';
ok "ab".ends-with($c), '.ends-with';
ok "abc".substr-eq($c, 1), '.substr-eq';
is-deeply "abc".split($c).List, ("a", "c"), '.split';
is-deeply "abcb".split(($c, "c")).List, ("a", "", "", ""), '.split with a list';
is-deeply "abcb".comb($c).List, ("b", "b"), '.comb';
is "abc".subst($c, "x"), 'axc', '.subst';
is ~"abc".match($c), 'b', '.match';
is "abc".trans($c => "Z"), 'aZc', '.trans';
is "abc".trans(($c, "c") => <x y>), 'axy', '.trans with a list';
my $s = "abc";
$s.subst-mutate($c, "x");
is $s, 'axc', '.subst-mutate';

for <contains index starts-with> -> $method {
    throws-like { "abc"."$method"($o) }, X::Multi::NoMatch, ".$method refuses an object that is not Cool";
}
throws-like { "abc".subst($o, "x") }, X::Multi::NoMatch, '.subst refuses it',
    message => /'match(Str:D: O:D, :g(Any))'/;

is "abc".subst("b", { $o }), 'abc', 'the replacement a block answers';
is "abc".subst("a", { $o }), 'bbc', 'the Str of the object a block answers';
is ~("abc" ~~ /$o/), 'b', '/$obj/';
is ~("abc" ~~ /a $o c/), 'abc', '/a $obj c/';
is ~("abc" ~~ /a "$o"/), 'ab', '/a "$obj"/';
$s = "abc";
$s.substr-rw(0, 1) = $o;
is $s, 'bbc', '.substr-rw = $obj';

sub warned(&code) {
    my $text;
    code();
    CONTROL { when CX::Warn { $text = .message; .resume } }
    $text
}
is warned({ warn $o }), 'b', 'warn $obj';
is warned({ warn $o, "a", 1 }), 'ba1', 'warn $obj, ...';
is warned({ warn [$o, 1] }), 'b1', 'warn [$obj, ...]';

class M { method message { "m" }; method Str { "s" } }
try die M.new;
is $!.message, 's', 'die with an object that has a message is no exception';
isa-ok $!, X::AdHoc, 'it is an X::AdHoc';
isa-ok $!.payload, M, 'with the object as its payload';
sub failing { fail M.new }
is failing().exception.message, 's', 'fail with it';
my $p = Promise.broken($o);
try await $p;
is $!.message, 'b', 'await of a promise broken with an object';
is $p.cause.message, 'b', 'its cause';

class F { method FALLBACK($name, |) { $name } }
is F.new.foo, 'foo', 'FALLBACK answers a call';
is-deeply F.new.*foo.List, (), '.* does not ask FALLBACK';
throws-like { F.new.+foo }, X::Method::NotFound, '.+ does not ask FALLBACK';
