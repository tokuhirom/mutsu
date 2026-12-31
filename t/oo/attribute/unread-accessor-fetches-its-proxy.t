use Test;

plan 8;

# A read-only accessor FETCHes from the Proxy its attribute is bound to, also
# when nothing uses the value.
my $fetched = 0;
class A {
    has $.v; has $.w is rw;
    submethod TWEAK {
        $!v := Proxy.new(FETCH => { $fetched++; 5 }, STORE => -> $, $v { });
        $!w := Proxy.new(FETCH => { $fetched++; 5 }, STORE => -> $, $v { });
        Nil
    }
}
my $o = A.new;
sub fetches(&code) { $fetched = 0; code(); $fetched }

is fetches({ for ^5 { $o.v; Nil } }), 5, 'a statement of its own';
is fetches({ for ^5 { $o.v; } }), 5, 'the last of a loop body';
is fetches({ for ^5 { my $x = $o.v } }), 5, 'an initializer reads once';
is fetches({ for ^5 { my $x = $o.v + 1 } }), 5, 'an operand reads once';
sub reads($p) { $p.v; 1 }
is fetches({ reads($o) for ^5 }), 5, 'in a sub';
is fetches({ for ^5 { my $i = $o; $i.v; Nil } }), 5, 'of a variable of the body';
is fetches({ for ^5 { $o.w; Nil } }), 0, 'an rw accessor hands out the Proxy';
is fetches({ for ^5 { my $x = $o.w } }), 5, 'which an initializer reads once';
