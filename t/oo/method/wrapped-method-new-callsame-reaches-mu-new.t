use Test;

plan 6;

# A wrapped method keeps the native base candidate its unwrapped call would
# defer to: a wrapped `method new { callsame }` still reaches `Mu.new`
# (OO::Monitors wraps every method of a `monitor`; Curlie's
# `method new(*%args) { my $self = callsame; ... }`).

class K {
    has $.opts is rw;
    method new(*%args) {
        my $self = callsame;
        $self.opts = %args;
        $self
    }
}
my @log;
K.^find_method('new').wrap: -> \SELF, | { @log.push: 'wrapper'; callsame };
my $k = K.new(a => 1);
isa-ok $k, K, 'the wrapped new builds an instance';
is-deeply $k.opts, {a => 1}, 'the inner callsame reached Mu.new';
is-deeply @log, ['wrapper'], 'the wrapper ran once';

class G {
    has $.n;
    method gist { 'G(' ~ callsame() ~ ')' }
}
G.^find_method('gist').wrap: -> \SELF, | { '[' ~ callsame() ~ ']' };
like G.new(n => 3).gist, /^ '[G(G.new(n => 3))]' $/, 'a wrapped gist defers to the default rendering';

class B { method hi { 'B' } }
class D is B { method hi { 'D' ~ callsame() } }
D.^find_method('hi').wrap: -> \SELF, | { 'W' ~ callsame() };
is D.new.hi, 'WDB', 'a wrapped method still defers to its parent';
is B.new.hi, 'B', 'the parent itself is not wrapped';
