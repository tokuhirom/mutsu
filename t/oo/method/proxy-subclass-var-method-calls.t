use Test;

plan 17;

# Private and public methods of a Proxy subclass, called on `.VAR`.
class P is Proxy {
    has $.n; has @!log;
    method !one($x)        { @!log.push($x); "one $x" }
    method !none           { "none $!n" }
    method !m($v)          { $v.^name }
    method !named(:$a = 3) { $a }
    method !me is raw      { self }
    method !dies           { die 'here' }
    method !set($v)        { $!n = $v; $!n }
    method go($v)   { self.VAR!one($v) }
    method none     { self.VAR!none }
    method m($v)    { self.VAR!m($v) }
    method named(*%h) { self.VAR!named(|%h) }
    method qual($v) { self.VAR!P::one($v) }
    method log      { @!log.join(',') }
    method me is raw { self.VAR!me }
    method boom     { self.VAR!dies }
    method set($v)  { self.VAR!set($v) }
    method name     { self.VAR.^name }
    method new(:$FETCH, :$STORE, :$n) is raw { callwith(:$FETCH, :$STORE).VAR!init($n) }
    method !init($n) is raw { $!n = $n; self }
}
my $fetched = 0;
my $p := P.new(FETCH => { $fetched++; 42 }, STORE => -> $, $ { }, n => 7);

is (1..3).map({ $p.VAR.go($_) }).join('|'), 'one 1|one 2|one 3', 'with an argument';
is $p.VAR.log, '1,2,3', 'the attributes are those of the Proxy';
is (1..3).map({ $p.VAR.none }).join('|'), 'none 7|none 7|none 7', 'without one';
is (1, 'a', 2, 'b').map({ $p.VAR.m($_) }).join('|'), 'Int|Str|Int|Str', 'of values of changing types';
is $p.VAR.named, 3, 'a named parameter left out';
is $p.VAR.named(:a(5)), 5, 'and given';
is $p.VAR.qual('q'), 'one q', 'with its class named';
is $p.VAR.set(8), 8, 'one that writes an attribute';
is $p.VAR.n, 8, 'which the accessor reads';
is $p.VAR.name, 'P', 'the class of .VAR in a method';
is $fetched, 0, 'nothing FETCHed';
is $p.VAR.me, 42, 'a method that hands back self gives the container';
throws-like { $p.VAR.boom }, Exception, message => 'here', 'an exception passes';
throws-like 'my $p := P.new(FETCH => { 1 }, STORE => -> $, $ { }, n => 1); $p.VAR!P::none', X::Method::Private::Permission, 'not from outside the class';
is $p.VAR.^name, 'P', '.VAR of a variable';
{
    my $q := P.new(FETCH => { 1 }, STORE => -> $, $ { }, n => 1);
    is ($p, $q).map({ .VAR.^name }).join(','), 'P,P', '.VAR of the topic';
    is-deeply ($q.VAR.none, $p.VAR.none), ('none 1', 'none 8'), 'two Proxies at one place';
}
