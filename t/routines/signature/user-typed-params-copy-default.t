use Test;

# A sub's parameter typed by a class, role or enum: `is copy`, and a
# positional one with a default.

plan 44;

enum Mode <slow fast>;
class K { has $.n = 1; method who() { "K$!n" } }
class Sub is K { }
role R { method r() { 'r' } }
class WithR does R { }

sub copy-pos(Mode $m is copy) { my $was = $m; $m = fast; "$was $m" }
sub copy-named(Mode :$m is copy) { my $was = $m // 'none'; $m = fast; "$was $m" }
sub copy-default(Mode :$m is copy = slow) { my $was = $m; $m = fast; "$was $m" }
sub copy-pos-default($a, Mode $m is copy = slow) { my $was = $m; $m = fast; "$was $m" }
sub copy-class(K $k is copy) { my $was = $k.who; $k = Sub.new(n => 9); "$was {$k.who}" }
sub copy-wrong(Mode $m is copy) { $m = 'text'; $m }
sub copy-wrong-named(K :$k is copy) { $k = 5; $k }
sub pos-enum($a, Mode $m = fast) { $m }
sub pos-class($a, K $k = K.new(n => 5)) { $k.who }
sub pos-type($a, K $k = K) { $k.^name }
sub pos-role($a, R $x = WithR.new) { $x.r }
sub pos-definite($a, K:D $k = K.new(n => 3)) { $k.who }
sub pos-two(Mode $m = slow, K $k = K.new) { $m ~ $k.who }
sub pos-earlier(Mode $m, Mode $n = $m) { "$m $n" }

my $k = K.new(n => 2);
for 1..3 -> $round {
    is (copy-pos(slow), copy-named(m => slow), copy-named(), copy-default(), copy-pos-default(1)).join('|'),
        'slow fast|slow fast|none fast|slow fast|slow fast', "is copy, enum, round $round";
    is copy-class($k), 'K2 K9', "is copy, class, round $round";
    is $k.who, 'K2', "the caller's variable is unchanged, round $round";
    is (pos-enum(1), pos-enum(1, slow)).join(' '), 'fast slow', "positional enum default, round $round";
    is (pos-class(1), pos-class(1, $k), pos-class(1, Sub.new)).join(' '), 'K5 K2 K1',
        "positional class default, round $round";
    is (pos-type(1), pos-type(1, Sub)).join(' '), 'K Sub', "type object as a default, round $round";
    is (pos-role(1), pos-role(1, WithR.new)).join, 'rr', "positional role default, round $round";
    is pos-definite(1), 'K3', "a :D default, round $round";
    is (pos-two(), pos-two(fast), pos-two(fast, $k)).join(' '), 'slowK1 fastK1 fastK2',
        "two defaults, round $round";
    is (pos-earlier(slow), pos-earlier(slow, fast)).join('|'), 'slow slow|slow fast',
        "a default that reads an earlier parameter, round $round";
}

for 1..2 {
    dies-ok { copy-wrong(slow) }, 'an is copy parameter keeps its type';
    dies-ok { copy-wrong-named(k => $k) }, 'a named one too';
    dies-ok { pos-enum(1, 'fast') }, 'a wrong argument for a positional with a default';
    dies-ok { pos-definite(1, K) }, 'a type object for a :D with a default';
}

# The type and the default are those the signature means.
{
    my class K { method who() { 'inner' } }
    is pos-class(1), 'K5', 'a caller\'s class of the name, default';
    dies-ok { pos-class(1, K.new) }, 'a caller\'s class of the name, given';
}

sub no-mode(--> Mu) { 'no mode' }
sub wrong($a, Mode $m = no-mode()) { $m }
for 1..2 {
    dies-ok { wrong(1) }, 'a default of a wrong type';
}

multi mm(Mode $m, K $k = K.new(n => 7)) { $k.who }
multi mm(Str $s, K $k is copy = K) { $k .= new; $s ~ $k.who }
is (mm(slow), mm('x'), mm(slow, $k), mm('x', $k)).join(' '), 'K7 xK1 K2 xK1', 'multi candidates';
is (mm(slow), mm('x'), mm(slow, $k), mm('x', $k)).join(' '), 'K7 xK1 K2 xK1', 'multi candidates again';
