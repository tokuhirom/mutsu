use Test;

plan 2;

# The FETCH and STORE of a Proxy may come from `&` variables (#26004).

is do { my &f = method { 42 }; my &s = method ($x) { }; my $p := Proxy.new(FETCH => &f, STORE => &s); $p = 4; ($p).gist }, '42',
    'my &f = method { 42 }; my &s = method ($x) { }; my $p := Proxy.new(FETCH => &f, STORE => &s); $p = 4';
is do { my class P is Proxy { method new(:&FETCH!, :&STORE!) is raw { self.Proxy::new(:&FETCH, :&STORE) } }; my $n; my $p := P.new(FETCH => method { 3 }, STORE => method ($x) { $n = $x }); $p = 5; ($n).gist }, '5',
    'my class P is Proxy { method new(:&FETCH!, :&STORE!) is raw { self.Proxy::new(:&FETCH, :&STORE) } }; my $n; my $p := P.new(FETCH => method { 3 }, STORE => method ($x) { $n = $x }); $p = 5';
