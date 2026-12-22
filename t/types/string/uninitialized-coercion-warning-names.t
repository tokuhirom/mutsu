use Test;

# "Use of uninitialized value" names the variable whose container was coerced,
# also for `.Str`, `.Numeric` and prefix `+`/`-` (#20654).

plan 41;

sub warning-of(&code) {
    my $msg;
    {
        CONTROL { when CX::Warn { $msg = .message.lines[0]; .resume } }
        code();
    }
    $msg // 'none';
}
sub in-str($name, $type) { "Use of uninitialized value {$name ?? "$name " !! ''}of type $type in string context." }
sub in-num($name, $type) { "Use of uninitialized value {$name ?? "$name " !! ''}of type $type in numeric context" }

my $u = Int;
my $any;
my %h = k => Int;
my @a = Int, 1;
class K { }
class A {
    has $!y; has %.h; has @.r;
    method scalar { $!y.Str }
    method hash { %!h<x>.Str }
    method array { @!r[2] + 1 }
}
my $k = K;
my $t = Int but role R { };

is warning-of({ $u.Str }), in-str('$u', 'Int'), '$u.Str';
is warning-of({ $u.Stringy }), in-str('$u', 'Int'), '$u.Stringy';
is warning-of({ $u.?Str }), in-str('$u', 'Int'), '$u.?Str';
is warning-of({ ($u).Str }), in-str('$u', 'Int'), '($u).Str';
is warning-of({ $u."Str"() }), in-str('$u', 'Int'), '$u."Str"()';
is warning-of({ my $m = 'Str'; $u."$m"() }), in-str('$u', 'Int'), '$u."$m"()';
is warning-of({ $k.Str }), in-str('$k', 'K'), 'a user class';
is warning-of({ $t.Str }), in-str('$t', 'Int+{R}'), 'a role-mixed type object';
is warning-of({ (my $q = Int).Str }), in-str('$q', 'Int'), 'a declaration';
is warning-of({ "{$u}" }), in-str('$u', 'Int'), 'an interpolated block';
is warning-of({ A.new.scalar }), in-str('$!y', 'Any'), 'an attribute';
is warning-of({ A.new.hash }), in-str(q[%!h{'x'}], 'Any'), 'a hash attribute element';

is warning-of({ %h<k>.Str }), in-str('%h', 'Int'), 'an existing hash element is its hash';
is warning-of({ ~%h<k> }), in-str('%h', 'Int'), 'the same for prefix ~';
is warning-of({ "%h<k>" }), in-str('%h', 'Int'), 'the same for interpolation';
is warning-of({ %h<zz>.Str }), in-str(q[%h{'zz'}], 'Any'), 'a missing hash element';
is warning-of({ @a[0].Str }), in-str('@a', 'Int'), 'an existing array element';
is warning-of({ @a[9].Str }), in-str('@a[9]', 'Any'), 'a missing array element';

is warning-of({ $any.Numeric }), in-num('$any', 'Any'), '$any.Numeric';
is warning-of({ $k.Int }), in-num('$k', 'K'), '$k.Int';
is warning-of({ +$any }), in-num('$any', 'Any'), '+$any';
is warning-of({ -$any }), in-num('$any', 'Any'), '-$any';
is warning-of({ $u.Numeric }), in-num('', 'Int'), 'a numeric type numifies its value, not a container';
is warning-of({ %h<z> + 1 }), in-num(q[%h{'z'}], 'Any'), 'a missing element in arithmetic';
is warning-of({ A.new.array }), in-num('@!r[2]', 'Any'), 'a missing attribute element in arithmetic';

# The name is the container's, which an alias shares.
my $al := $u;
sub rw($x is rw) { $x.Str }
sub copied($x is copy) { $x.Str }
is warning-of({ $al.Str }), in-str('$u', 'Int'), 'a := alias';
is warning-of({ my \r = $u; r.Str }), in-str('$u', 'Int'), 'a sigilless alias';
is warning-of({ rw($u) }), in-str('$u', 'Int'), 'an is rw parameter';
is warning-of({ copied($u) }), in-str('$x', 'Int'), 'an is copy parameter is its own';
is warning-of({ .Str given $u }), in-str('$u', 'Int'), 'given';
is warning-of({ .Str for $u }), in-str('$u', 'Int'), 'for';
is warning-of({ given $u { when Int { .Str } } }), in-str('$u', 'Int'), 'when inside given';

# No container, no name.
my $b := Int;
sub ro($x) { $x.Str }
is warning-of({ $b.Str }), in-str('', 'Int'), 'bound to a value';
is warning-of({ ~$b }), in-str('', 'Int'), 'bound to a value, prefix ~';
is warning-of({ "$b" }), in-str('', 'Int'), 'bound to a value, interpolated';
is warning-of({ ro($u) }), in-str('', 'Int'), 'a readonly parameter';
is warning-of({ for @a -> $e { $e.Str; last } }), in-str('', 'Int'), 'a readonly loop parameter';
is warning-of({ @a.map(-> $q { $q.Str }).sink }), in-str('', 'Int'), 'a map parameter';
is warning-of({ Int.Str }), in-str('', 'Int'), 'a type name';

# The warning reaches the handler, and the routine goes on after it, when the
# routine is called from another routine.
sub glued($x) { $x.Str ~ 'b' }
sub outer { glued(Int) }
is warning-of({ outer() }), in-str('', 'Int'), 'called from a routine';
{
    CONTROL { when CX::Warn { .resume } }
    is outer(), 'b', 'the rest of the routine runs';
}
