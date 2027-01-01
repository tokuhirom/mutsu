# `%!h{$k}:delete` in a method that runs hot, and so in its compiled body,
# when nothing else in the method reads the attribute. TAP is printed by hand:
# a program that loads Test does not reach every compiled path.
my $n = 0;
my $failed = 0;
sub check($got, $want, $name) {
    my $ok = $got.raku eq $want.raku;
    $failed++ unless $ok;
    say ($ok ?? 'ok ' !! 'not ok ') ~ ++$n ~ " - $name";
    say "# got {$got.raku}, wanted {$want.raku}" unless $ok;
}
sub repeated(&run) { my $last; for ^900 { $last = run() }; $last }

class P {
    has %.h;
    has %!typed is default(7);
    has Int %!int;
    has @.a = 1, 2, 3;
    has %.cell;
    has $.n = 0;
    method set($k, $v) { %!h{$k} = $v }
    method h-of { %!h }
    method del($k) { %!h{$k}:delete }
    method del-const { %!h<a>:delete }
    method del-public($k) { %.h{$k}:delete }
    method del-list(@k) { (%!h{@k}:delete).List }
    method del-words { (%!h<a b>:delete).List }
    method del-all { (%!h{*}:delete).sort.List }
    method del-if($k) { if %!h{$k}:delete { 'was' } else { 'none' } }
    method del-store($k) { $!n = $!n + 1; %!h{$k}:delete; $!n }
    method del-map(@k) { @k.map({ %!h{$_}:delete }).List }
    method del-for(@k) { for @k { %!h{$_}:delete }; %!h.elems }
    method del-typed($k) { %!typed{$k}:delete }
    method del-int($k) { %!int{$k}:delete }
    method set-int($k) { %!int{$k} = 4 }
    method del-elem { @!a[2]:delete }
    method take($k) { my $v = %!h{$k}:delete; $v.defined ?? $v !! 'nothing' }
    method rebind(%o) { %!h := %o }
    method del-adverb($k) { (%!h{$k}:delete:k).raku }
    method del-not($k) { %!h{$k}:!delete }
    method del-int-key($i) { %!h{$i}:delete }
    method del-junction { (%!h{any('a', 'b')}:delete).^name }
}
class Q is P { method sub-del($k) { self.del($k) } }

my $p = P.new;
check (repeated { $p.set('a', 5); $p.del('a') }), 5, 'the removed value';
check (repeated { $p.del('a') }), Any, 'an absent key';
check $p.h.elems, 0, 'nothing left';
check (repeated { $p.set('a', 6); $p.del-const }), 6, 'a key written out';
check (repeated { $p.set('a', 7); $p.del-public('a') }), 7, 'through %.h';
check (repeated { $p.set('a', 1); $p.set('b', 2); $p.del-list(<a b>) }), (1, 2), 'a list of keys';
check (repeated { $p.set('a', 1); $p.set('b', 2); $p.del-words }), (1, 2), '<a b>';
check (repeated { $p.set('a', 1); $p.set('b', 2); $p.del-all }), (1, 2), '{*}';
check $p.h.elems, 0, 'all gone';
check (repeated { $p.set('a', 1); $p.del-if('a') }), 'was', 'as a condition, true';
check (repeated { $p.del-if('a') }), 'none', 'as a condition, false';
check (repeated { $p.del-store('a') }), 900, 'after a store';
check $p.n, 900, 'each store made once';
check (repeated { $p.set('a', 1); $p.set('b', 2); $p.del-map(<a b>) }), (1, 2), 'in a .map block';
check (repeated { $p.set('a', 1); $p.set('b', 2); $p.del-for(<a c>) }), 1, 'in a for';
check (repeated { $p.del-typed('x') }), 7, 'is default';
check (repeated { $p.set-int('a'); $p.del-int('a') }), 4, 'a typed hash';
check (repeated { $p.del-int('zz') }), Int, 'absent from a typed hash';
check (repeated { P.new.del-elem }), 3, 'an array element';
check (repeated { $p.set('a', 8); $p.take('a') }), 8, 'into a variable';
check (repeated { $p.take('a') }), 'nothing', 'into a variable, absent';
check (repeated { $p.set('a', 3); $p.del-not('a') }), 3, ':!delete';
check $p.h<a>, 3, 'which keeps it';
check (repeated { $p.set('3', 9); $p.del-int-key(3) }), 9, 'an Int key';
check (repeated { $p.set('a', 3); $p.del-adverb('a') }), '"a"', ':delete:k';
check (repeated { $p.del-junction }), 'Junction', 'a Junction of keys';

my %o = a => 1, b => 2;
my $r = P.new;
$r.del('a') for ^900;
$r.rebind(%o);
check $r.del('a'), 1, 'from a hash bound later';
check %o.elems, 1, 'which the caller sees';
my $h := $r.h-of;
check $r.del('b'), 2, 'again';
check $h.elems, 0, 'and the returned hash';

my $q = Q.new(h => { a => 1, b => 2 });
check $q.sub-del('a'), 1, 'an inherited method';
check $q.h.elems, 1, 'on its own object';
my $value = 5;
my $s = P.new;
$s.h<k> := $value;
check $s.del('k'), 5, 'a bound entry';
check $value, 5, 'the variable stays';
check (try { P.del('a'); 'lived' }) // 'died', 'died', 'on the type object';
check (repeated { my $t = P.new(h => { a => 1 }); $t.del('a'); $t.h.elems }), 0, 'a new object each time';
say "1..$n";
exit 1 if $failed;
