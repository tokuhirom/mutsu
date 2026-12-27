use Test;

# Parameter declarations that rakudo refuses at compile time.

plan 26;

for (
    'sub f(@a is rw) { }'              => '@a',
    'sub f(%h is rw) { }'              => '%h',
    'sub f(:@a is rw) { }'             => '@a',
    'sub f(*@a is rw) { }'             => '@a',
    'sub f(:a(@b)! is rw) { }'         => '@b',
    'sub f($x (@a is rw)) { }'         => '@a',
    'my &f = -> $x, %h is rw { }'      => '%h',
    'for 1 -> @a is rw { }'            => '@a',
) -> (:key($code), :value($name)) {
    throws-like { $code.EVAL }, Exception,
        message => /"For parameter '$name'" .* "Can only use 'is rw' on a scalar"/, $code;
}
for (
    'sub f(&c is rw) { }'     => '&c',
    'sub f(\t is rw) { }'     => 't',
    'sub f(|c is rw) { }'     => 'c',
    'my &f = -> &c is rw { }' => '&c',
) -> (:key($code), :value($name)) {
    throws-like { $code.EVAL }, Exception,
        message => /^ "Can only use 'is rw' on a scalar ('\$' sigil) parameter, not '$name'"/, $code;
}
lives-ok { 'sub f($x is rw, @ is rw, *$y is rw) { }'.EVAL }, 'a scalar or an anonymous one';

for (
    'sub f($o ($x) is copy) { }',
    'sub f($o ($x)?) { }',
    'sub f(:$o ($x)!) { }',
    'sub f(@o [$x] is copy) { }',
    'sub f(&c ($x) is copy) { }',
    'sub f(\o ($x) is copy) { }',
    'sub f(|c ($x) is raw) { }',
    'sub f(:n($p) ($x) is copy) { }',
    'my &f = -> $o ($x) is copy { }',
) -> $code {
    throws-like { $code.EVAL }, X::Syntax::Malformed, message => /'Malformed parameter'/, $code;
}
lives-ok { 'sub f($o is copy ($x), ($y) is copy, :$p! ($z)) { }'.EVAL },
    'the marker and the traits come before the parts';

sub unpacks(Pair (:$key)) { $key }
throws-like { unpacks(a => 1) }, Exception, message => /"Too few positionals passed to 'unpacks'"/,
    'a sub-signature: the error names the routine';
my &block = -> ($a) { $a };
throws-like { block() }, Exception, message => /"Too few positionals passed to '<anon>'"/,
    'and a block is <anon>';
class A { method m(($a)) { $a } }
throws-like { A.m }, Exception, message => /"Too few positionals passed to 'm'; expected 2"/,
    'and a method';
