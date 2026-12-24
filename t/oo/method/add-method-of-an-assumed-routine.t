use Test;

plan 7;

# `^add_method` with a code object whose parameters are filled by more than its
# signature: the method calls that code object (#23470).
class V { }
sub f($a, $self, $b = 'none') { "$a {$self.^name} $b" }
V.^add_method('assumed', &f.assuming(3));
is V.new.assumed, '3 V none', 'an assumed positional';
is V.new.assumed(8), '3 V 8', 'before the arguments of the call';

sub g($self, :$k, :$l = 'none') { "$k $l" }
V.^add_method('named', &g.assuming(:k(3)));
is V.new.named, '3 none', 'an assumed named argument';
is V.new.named(:l<y>), '3 y', 'beside one of the call';

my &h = sub ($a, $self) { "$a" };
V.^add_method('anon', &h.assuming(4));
is V.anon, '4', 'an anonymous sub';

V.^add_method('block', { 'b' ~ $_.^name });
is V.new.block, 'bV', 'the topic of a block is the invocant';
V.^add_method('pointy', -> $self, $x { $self.^name ~ $x });
is V.new.pointy(2), 'V2', 'a pointy block';
