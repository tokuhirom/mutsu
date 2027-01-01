# `$/`, `$0` and `$<x>` in a routine whose own regex literals set them: the
# compiled body holds the Match itself (#22733). The calls repeat so that the
# compiled bodies run too.
# The TAP is printed by hand: `use Test` keeps some bodies from being compiled.
my $n = 0;
my $failed = 0;
sub check($got, $want, $what) {
    $n++;
    if $got eqv $want {
        say "ok $n - $what";
    }
    else {
        $failed++;
        say "not ok $n - $what";
        say "# got {$got.raku}, wanted {$want.raku}";
    }
}
sub repeated(&code) {
    my $first = code();
    for ^2500 {
        my $again = code();
        return "changed from {$first.raku} to {$again.raku}" unless $again eqv $first;
    }
    $first
}


class P {
    has $.k;
    has $.w;
    has $.n = 0;
    has @.log;
    method id($x) { $x }
    method first($s) { $s ~~ /(\d+)/ ?? +$0 !! 0 }
    method named($s) { $s ~~ /$<key>=(\w+) '=' $<val>=(.*)/ ?? "$<val>:$<key>" !! 'none' }
    method both($s) { if $s ~~ /(\w) $<x>=(\d)/ { ~$0 ~ $<x> ~ $/ } else { 'none' } }
    method index($s) { if $s ~~ /(\w)(\d)/ { $/[1] ~ $/[0] } else { 'none' } }
    method span($s) { if $s ~~ /\d+/ { $/.from ~ '-' ~ $/.to } else { 'none' } }
    method fields($s) { return Nil unless $s ~~ /^ (\w+) '=' (.*) $/; $!k = ~$0; $!w = ~$1; $!k ~ '/' ~ $!w }
    method called($s) { if $s ~~ /(\d+)/ { self.id(~$0) ~ self.id($0.Int) } else { 'none' } }
    method listed($s) { if $s ~~ /(\w)(\d)/ { ($0, $1).join('+') } else { 'none' } }
    method missing($s) { $s ~~ /(x)?b/; $0.defined ?? 'has' !! 'has not' }
    method many($s) { $s ~~ /(\w)+/; $0.elems }
    method failed($s) { $s ~~ /(\d)/; $s ~~ /(x)/; $0.defined }
    method failed-slash($s) { $s ~~ /(\d)/; $s ~~ /(x)/; $/.defined }
    method before { my $d = $0.defined; 'a1' ~~ /(\d)/; "$d $0" }
    method twice($s) { $s ~~ /(\d)/; my $a = ~$0; $s ~~ /(\w)/; $a ~ $0 }
    method kept($s) { my $m = $s ~~ /(\d)(\d)?/; $s ~~ /\w/; "$m[0] $/" }
    method looped($s) { my $r = ''; for 1..3 { $s ~~ /(\d)/; $r ~= $0 }; $r ~ $0 }
    method while-match { my $s = 'a1b2'; my $r = ''; while $s ~~ /(\d)(.*)/ { $r ~= $0; $s = ~$1 }; $r }
    method effect($s) { $s ~~ /(\d+)/; $!n++; @!log.push(~$0); my $x = @!log.pop; $x ~ $0 }
    method block($s) { $s ~~ /(\d+)/; (1, 2).map({ $_ ~ $0 }).join(',') }
    method substituted($s) { $s ~~ /(\d+)/; my $t = $s.subst(/(\w)/, 'z'); $t ~ $0 }
    method not($s) { $s !~~ /(\d)/ ?? 'no' !! "yes $0" }
    method negated($s) { unless $s ~~ /(\d)/ { return 'no' }; ~$0 }
    method junction($s) { $s ~~ /(b)|(\d)/; ($0 // '-') ~ ($1 // '-') }
    method nested($s) { $s ~~ /((\w)(\d))/; ~$0[1] }
    method raku($s) { $s ~~ /(\d)/; $/.raku.contains('from') }
    method dq($s) { if $s ~~ /(\w)$<d>=(\d)/ { "$0-$<d>-$/[0]-$/<d>" } else { 'none' } }
    method maybe($a, $n) { $a ~~ /(a)/ if $n < 2; $/ }
    method maybe-first($a, $n) { $a ~~ /(a)/ if $n < 2; $0 }
    method maybe-named($a, $n) { $a ~~ /$<x>=(a)/ if $n < 2; $<x> }
    method early($a, $n) { return $/ if $n > 1; $a ~~ /(a)/; ~$/ }
    method either($a, $n) { $n > 2 || $a ~~ /(b)/ ?? $/ !! $0.defined }
    method inner($z) { $z ~~ /(.)/; $0 }
    method after-call($a, $n) { $a ~~ /(a)/ if $n < 2; my $k = self.inner($a); $/.from }
    method error-first($n) { my $e = $!; try { die 'x' if $n }; $e }
    method str($x) { ~$x }
    method num($x) { +$x }
    method trying($s) { my $r = 'none'; try { $s ~~ /(\d)/; $r = ~$0 }; $r ~ $0 }
}
my $p = P.new;
check (repeated { $p.first('ab12') }), 12, '$0 in a ternary';
check $p.first('ab'), 0, 'the other branch';
check (repeated { $p.named('a=b') }), 'b:a', '$<name> in a string';
check (repeated { $p.both('ab12') }), 'b1b1', '$0, $<x> and $/';
check (repeated { $p.index('b1') }), '1b', '$/[0]';
check (repeated { $p.span('ab12') }), '2-4', '$/.from and .to';
check (repeated { $p.fields('k=v w') }), 'k/v w', 'captures stored in attributes';
check $p.fields('nothing'), Nil, 'a match that fails';
check (repeated { $p.called('a7') }), '77', 'captures as arguments';
check (repeated { $p.listed('b1') }), 'b+1', 'a list of captures';
check (repeated { $p.missing('ab') }), 'has not', 'an optional capture that is not there';
check (repeated { $p.many('abc') }), 3, 'a quantified capture';
check (repeated { $p.failed('a1') }), False, '$0 after a match that fails';
check (repeated { $p.failed-slash('a1') }), False, '$/ after a match that fails';
check (repeated { $p.before }), 'False 1', '$0 before the first match';
check (repeated { $p.twice('a1') }), '1a', 'two matches';
check (repeated { $p.kept('a12') }), '1 a', 'a Match kept in a variable';
check (repeated { $p.looped('a1') }), '1111', 'matches in a loop';
check (repeated { $p.while-match }), '12', 'a match as the condition of a while';
check (repeated { $p.effect('a12') }), '1212', '$0 after an effect';
check (repeated { $p.block('a12') }), '112,212', '$0 in a block';
check (repeated { $p.not('a1') }), 'yes 1', '$0 after !~~';
check $p.not('a'), 'no', '!~~ that holds';
check (repeated { $p.negated('a1') }), '1', '$0 after unless';
check (repeated { $p.junction('a1') }), '1-', 'an alternation';
check (repeated { $p.nested('b1') }), '1', 'a nested capture';
check (repeated { $p.raku('a1') }), True, '$/.raku';
check (repeated { $p.trying('a1') }), '11', 'a match in a try';
check (repeated { $p.first(<x 5 y>) }), 5, 'a List as the subject';
check (repeated { $p.first(42) }), 42, 'an Int as the subject';
check (repeated { $p.dq('ab1') }), 'b-1-b-1', 'captures in a string';
sub kinds(&run) {
    my %seen;
    %seen{run($_ % 4).^name}++ for ^2000;
    %seen.sort.map({ .key ~ '=' ~ .value }).join(' ')
}
check kinds({ $p.maybe('a', $_) }), 'Match=1000 Nil=1000', '$/ is Nil when nothing was matched';
check kinds({ $p.maybe-first('a', $_) }), 'Match=1000 Nil=1000', '$0 too';
check kinds({ $p.maybe-named('a', $_) }), 'Match=1000 Nil=1000', 'and $<x>';
check kinds({ $p.early('a', $_) }), 'Nil=1000 Str=1000', 'returned before the match';
check kinds({ $p.either('b', $_) }), 'Match=1500 Nil=500', 'the other side of ||';
check kinds({ $p.after-call('a', $_) }), 'Int=1000 Nil=1000', 'asked after a call that matches';
check kinds({ $p.error-first($_) }), 'Any=2000', 'a variable given $! before an error';
check (repeated { $p.str(12) }), '12', '~ of an Int';
check $p.str(1.5), '1.5', '~ of a Rat';
check $p.str(2e0), '2', '~ of a Num';
check $p.str(True), 'True', '~ of a Bool';
check $p.str(<a b>), 'a b', '~ of a List';
check $p.str(<5>), '5', '~ of an allomorph';
check $p.str(class { method Str { 'own' } }.new), 'own', '~ of an object';
check (repeated { $p.num('12') }), 12, '+ of a Str';
check $p.num(' 0x1F '), 31, '+ of a Str with a radix prefix';
check $p.num('1.5'), 1.5, '+ of a decimal Str';
check $p.num('1/2'), 0.5, '+ of a fraction Str';
check $p.num(''), 0, '+ of an empty Str';
check $p.num('x').defined, False, '+ of a Str that is no number';
check $p.num(2e0), 2e0, '+ of a Num';
check $p.num(True), 1, '+ of a Bool';
check $p.num(<a b>), 2, '+ of a List';
check $p.num(<5>), 5, '+ of an allomorph';
check $p.num(2.5), 2.5, '+ of a Rat';

'outer9' ~~ /(\d)/;
$p.twice('a1') for ^2500;
check "$0 $/", '9 9', q{the caller's captures stay its own};

sub pair($s) { $s ~~ /^ (<[a..z]>+) \s* ':' \s* (\d+) $/ ?? (~$0 => +$1) !! Nil }
check (repeated { pair('abc : 12') }), (abc => 12), 'a sub';
say "1..$n";
exit $failed ?? 1 !! 0;
