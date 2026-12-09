use Test;

# A role header may name a parameterized parent type (`role R is Hash[K, V]`),
# as a class header and a `does` clause already could. It used to be a parse
# error ("Two terms in a row" / "Missing block"); Net::Telnet's
# `my role TypedStorage[::TValue] is Hash[Request, TelnetOption]` is the shape.

plan 4;

class Req { has $.v }

my role TS[::TValue] is Hash[Req, Str] {
    method request(Str $k --> Req) {
        self.EXISTS-KEY($k) ?? self.AT-KEY($k) !! self.BIND-KEY($k, Req.new(:v(TValue.^name)))
    }
}

my $s = TS[Int].new;
is $s.request('a').v, 'Int', 'the role sees its own type parameter';
is $s.elems, 1, 'the parent Hash stores the entry';
ok $s ~~ Hash, 'the punned role inherits the parent';

class C does TS[Str] { }
my $c = C.new;
$c.request('k');
ok $c<k> ~~ Req, 'a class doing the role gets the parent too';
