# Routines and closures for t/**/closure-calls-that-pass-variables.t.
unit module ClosureCallees;
sub inc($v is rw) is export { $v++; $v }
sub raw(\v) is export { v = 9; v }
sub plain($v) is export { $v }
sub named($v, :$k, :$l is copy = 2) is export { $l++; "$v:{$k // 'none'}:$l" }
sub named-rw(:$k! is rw) is export { $k++; $k }
multi sub many(Int $v, :$k) is export { "int$v" ~ ($k // '') }
multi sub many(Str $v, :$k) is export { "str$v" ~ ($k // '') }
sub term-sub is export { 'term' }
sub infix:<joined>($a, $b) is export { "$a+$b" }
sub callers-topic is export { CALLER::<$_> // 'undef' }
my $offset = 100;
my @table = 10, 20;
sub helper($v, :$k) { "module:{$v + $offset}:{$k // ''}" }
sub closures is export {
    -> $x { my $u = $x + 1; helper($u, k => @table) },
    -> $x { my $u = $x; inc($u); $u + $offset },
    -> +@a { my $v = [+] @a.map(-> $q { $q + $offset }); $v },
    -> &g, $x { my $u = $x; g($u); "$u {helper($u)}" }
}
