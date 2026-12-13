use Test;

# The fast binder keeps a plain named scalar parameter (`:$k`) in its slot,
# as it keeps a plain positional one: nothing writes it into the frame env
# by name. Every way a body or a callee can still reach it by name must see
# the bound value, and it stays read-only.

plan 13;

class C {
    method plus($a, :$k = 3) { $a + $k }
    method closure(:$k = 5) { my &f = { $k * 2 }; f() }
    method nested-sub(:$k = 4) { my sub inner { $k + 1 }; inner() }
    method by-eval(:$k = 7) { EVAL '$k + 1' }
    method assign(:$k = 1) { $k = 2; $k }
    method optional(:$k) { $k // 'undef' }
    method copy(:$k is copy = 1) { $k += 10; $k }
    method rw-callee($v is rw) { $v = 99 }
    method pass-rw(:$k = 1) { self.rw-callee($k) }
    method interp(:$q = 9) { "{$q}x" }
    method shadow(:$k = 'param') { my $r = 'caller'; $k }
}

my $o = C.new;
my $k = 'outer';
is $o.plus(1), 4, 'the constant default';
is $o.plus(1, :k(10)), 11, 'a supplied named argument';
is $o.closure, 10, 'a closure in the body reads it';
is $o.closure(:k(2)), 4, 'the same with a supplied value';
is $o.nested-sub, 5, 'a nested sub reads it';
is $o.by-eval, 8, 'EVAL in the body sees it by name';
throws-like { $o.assign }, Exception, message => /readonly/, 'it is read-only';
is $o.optional, 'undef', 'an omitted optional';
is $o.optional(:k<z>), 'z', 'a supplied optional';
is $o.copy(:k(5)), 15, 'is copy keeps a writable copy';
throws-like { $o.pass-rw }, X::Parameter::RW, 'it cannot be bound to an is rw parameter';
is $o.interp, '9x', 'string interpolation reads it';
is $o.shadow, 'param', 'a caller variable of the same name does not leak in';
