use Test;

# Methods called on a type object with a role mixed in (`P but R`), many times
# each: the call must keep seeing the role, the class and the type object.

plan 41;

role Mk { method k { 'k' }; method who { 'Mk:' ~ self.^name } }
role Mz { method z { 'z' } }
class P {
    has $.v = 1;
    method m         { 'm' }
    method me        { self }
    method via       { self.m ~ self.k }
    method a($x)     { "a$x" }
    method opt($x = 5) { "o$x" }
    method named(:$n = 2) { "n$n" }
    method slurpy(*@a) { @a.elems }
    method who       { 'P' }
    method def       { self.defined }
    method made      { self.new.v }
    method attr      { $!v }
    method b(&c)     { c(self) }
    method cls       { ::?CLASS.^name }
    method lang($o)  { self === $o }
    method !p        { 'priv' }
    method pp        { self!p }
    multi method d(P:U:) { 'U' }
    multi method d(P:D:) { 'D' }
    multi method t(Int $) { 'Int' }
    multi method t(Str $) { 'Str' }
    method Str       { 'str' }
}
my \MX = P but Mk;
sub rep(&c) { (^12).map({ c() }).unique.join('|') }

is rep({ MX.m }), 'm', "the class's method";
is rep({ MX.k }), 'k', "the role's method";
is rep({ MX.via }), 'mk', 'both through self';
is rep({ MX.who }), 'Mk:P+{Mk}', "the role's method hides the class's";
is rep({ MX.a(3) ~ MX.a('q') }), 'a3aq', 'with an argument';
is rep({ MX.opt ~ MX.opt(1) }), 'o5o1', 'with a default';
is rep({ MX.named ~ MX.named(:n(7)) }), 'n2n7', 'with a named parameter';
is rep({ MX.slurpy(1, 2, 3) }), '3', 'with a slurpy';
is rep({ MX.def }), 'False', 'the invocant is undefined';
is rep({ MX.me === MX }), 'True', 'the invocant is the type object itself';
is rep({ MX.me.^name }), 'P+{Mk}', 'and is named so';
is rep({ MX.lang(MX) }), 'True', 'self in the body is that type object';
is rep({ MX.me ~~ Mk && MX.me ~~ P }), 'True', 'and does the role';
is rep({ MX.made }), '1', 'an instance made by the method';
is rep({ MX.new.via }), 'mk', 'the instance answers';
is rep({ MX.b({ .^name }) }), 'P+{Mk}', 'passed to a block';
is rep({ MX.cls }), 'P', '::?CLASS in the class';
is rep({ MX.pp }), 'priv', 'a private method';
is rep({ MX.t(1) ~ MX.t('a') }), 'IntStr', 'a multi on the argument';
is rep({ MX.d }), 'U', 'a multi on definedness';
is rep({ (MX, MX.new).map(*.d).join }), 'UD', 'type object and instance at one call';
dies-ok { MX.attr for ^5 }, 'an attribute of a type object';
dies-ok { MX.nope for ^5 }, 'an unknown method';
is rep({ (P, MX).map(*.who).join(',') }), 'P,Mk:P+{Mk}', 'with and without the role at one call';

# Several compositions at one call.
{
    my \MW = P but Mz;
    is rep({ (MX, MW).map({ .?k // '-' }).join }), 'k-', 'two compositions';
    is rep({ (MX, MW).map({ .me.^name }).join(',') }), 'P+{Mk},P+{Mz}', 'each its own self';
    my \MB = MX but Mz;
    is rep({ MB.k ~ MB.z ~ MB.m }), 'kzm', 'a role on top of another';
}

# A parametric role.
role T1[::T] { method ty { T.^name } }
{
    my @t = (P but T1[Int]), (P but T1[Str]);
    is rep({ @t.map(*.ty).join(',') }), 'Int,Str', 'a parametric role';
}

# Redispatch.
class Q is P { method m { 'Q' ~ callsame } }
role Rm { method m { 'R' ~ callsame } }
{
    my \QX = Q but Rm;
    is rep({ QX.m }), 'RQm', 'callsame from the role into the class';
    my \QK = Q but Mk;
    is rep({ QK.m }), 'Qm', 'callsame below the class';
}

# Later changes are seen.
{
    class L { method m { 'old' } }
    my \LX = L but Mk;
    sub call { LX.m }
    is rep({ call() }), 'old', 'before';
    my $h = L.^lookup('m').wrap(-> | { 'wrapped' });
    todo "Rakudo's call site keeps its old answer", 1 if $*RAKU.compiler.name eq 'rakudo';
    is call(), 'wrapped', 'a wrapper';
    L.^lookup('m').unwrap($h);
    is call(), 'old', 'and without it';
}

# A mixed-in accessor, and names the type object answers itself.
role Ma { has $.z = 3; method zz { 'zz' } }
{
    my \AX = P but Ma;
    is rep({ AX.zz }), 'zz', 'a role with an attribute';
    dies-ok { AX.z for ^3 }, 'its accessor on the type object';
    is rep({ AX.new.z }), '3', 'and on an instance';
}
is rep({ MX.^name }), 'P+{Mk}', 'the name';
is rep({ MX.new.Str }), 'str', 'Str of an instance';

# A proto method's own body runs around its candidates.
{
    class Pr {
        proto method d($) { my $*I = 7; {*} }
        multi method d(Int $) { "i$*I" }
        multi method d(Str $) { "s$*I" }
        proto method e($) {*}
        multi method e(Int $) { 'ei' }
        multi method e(Str $) { 'es' }
    }
    my \PX = Pr but Mk;
    is rep({ PX.d(1) ~ PX.d('a') }), 'i7s7', 'a proto method with a body';
    is rep({ PX.e(1) ~ PX.e('a') }), 'eies', 'and one without';
}

# A native candidate is chosen by where the argument comes from.
{
    class Nt { multi method t(int $) { 'nat' }; multi method t(Int $) { 'box' } }
    my \NX = Nt but Mk;
    my int $i = 1;
    my Int $j = 2;
    is (^6).map({ NX.t($i) ~ NX.t($j) }).unique.join('|'), 'natbox', 'a native candidate';
}
