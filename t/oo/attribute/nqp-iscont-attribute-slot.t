use Test;
use nqp;

plan 3;

# `nqp::iscont($!a)` answers from the attribute's slot without building its
# `.VAR` object (#18832). Every binding shape answers as on rakudo: a plain,
# native, object or Proxy attribute is a container, and a slot `:=`-bound to a
# value or an aggregate is not.
my class C {
    has $.plain = 1;
    has int $.nat = 2;
    has num $.natn = 2e0;
    has str $.nats = 's';
    has $.bound;
    has $.agg;
    has $.hagg;
    has $.cont;
    has Mu $.prox;
    has $.obj = C;
    has $.inst;
    method setup() {
        $!bound := 42;
        $!agg := [1, 2];
        $!hagg := { a => 1 };
        my $x = 5;
        $!cont := $x;
        $!prox := Proxy.new(FETCH => -> $ { 7 }, STORE => -> $, $ { });
        $!inst = Pair.new(1, 2);
        self
    }
    method report() {
        my @out;
        for <plain nat natn nats bound agg hagg cont prox obj inst> {
            my $n = $_;
            my @r = do given $n {
                when 'plain' { nqp::iscont($!plain), nqp::isrwcont($!plain), nqp::iscont_i($!plain) }
                when 'nat'   { nqp::iscont($!nat), nqp::isrwcont($!nat), nqp::iscont_i($!nat) }
                when 'natn'  { nqp::iscont($!natn), nqp::isrwcont($!natn), nqp::iscont_n($!natn) }
                when 'nats'  { nqp::iscont($!nats), nqp::isrwcont($!nats), nqp::iscont_s($!nats) }
                when 'bound' { nqp::iscont($!bound), nqp::isrwcont($!bound), nqp::iscont_i($!bound) }
                when 'agg'   { nqp::iscont($!agg), nqp::isrwcont($!agg), nqp::iscont_i($!agg) }
                when 'hagg'  { nqp::iscont($!hagg), nqp::isrwcont($!hagg), nqp::iscont_i($!hagg) }
                when 'cont'  { nqp::iscont($!cont), nqp::isrwcont($!cont), nqp::iscont_i($!cont) }
                when 'prox'  { nqp::iscont($!prox), nqp::isrwcont($!prox), nqp::iscont_i($!prox) }
                when 'obj'   { nqp::iscont($!obj), nqp::isrwcont($!obj), nqp::iscont_i($!obj) }
                when 'inst'  { nqp::iscont($!inst), nqp::isrwcont($!inst), nqp::iscont_i($!inst) }
            };
            @out.push: "$n=@r.join()";
        }
        @out.join(' ')
    }
}

is C.new.report,
    'plain=110 nat=111 natn=111 nats=111 bound=110 agg=110 hagg=110 cont=110 prox=110 obj=110 inst=110',
    'freshly built attributes are containers';
is C.new.setup.report,
    'plain=110 nat=111 natn=111 nats=111 bound=000 agg=000 hagg=000 cont=110 prox=110 obj=110 inst=110',
    'a slot bound to a value or an aggregate is not a container';

# The Proxy-subclass invocant of #18832's repro: a plain value attribute.
my class AP is Proxy { has Mu $.val; method m3() { nqp::iscont($!val) } }
my $p := AP.new(FETCH => -> $ { 42 }, STORE => -> $, $ { });
my $ok = 0;
$ok += $p.VAR.m3 for ^10;
is $ok, 10, 'a Proxy subclass method sees its attribute as a container';
