unit module ImportedProtoFamily;

# Families with a proto, called through an import
# (t/modules/import-export/imported-proto-family-call.t).
constant TAG = 'module';
my $wheres = 0;

our proto sub size($a) is export {*}
multi sub size(Int:D $a where { $wheres++; $a > 100 }) { "{TAG} big" }
multi sub size(Int:D $a) { "{TAG} small" }
multi sub size(Str:D $a) { "{TAG} str" }
our sub wheres() is export { $wheres }

our proto sub opt($a, |) is export {*}
multi sub opt(Int:D $a, :$k = 'none') { "int $k" }
multi sub opt(Str:D $a, :$k = 'none') { "str $k" }

our proto sub bump($a is rw, $by) is export {*}
multi sub bump($a is rw, Int:D $by) { $a += $by }
multi sub bump($a is rw, Str:D $by) { $a ~= $by }

our proto sub around($a) is export { 'proto(' ~ {*} ~ ')' }
multi sub around(Int:D $a) { 'int' }
multi sub around(Str:D $a) { 'str' }

our proto sub small(Int:D $a where * < 10, $b) is export {*}
multi sub small($a, Int:D $b) { 'int' }
multi sub small($a, Str:D $b) { 'str' }

our proto sub dies($a) is export {*}
multi sub dies(Int:D $a) { die "died on $a" }
multi sub dies(Str:D $a) { "ok $a" }

our proto sub sum-of(@a, $b) is export {*}
multi sub sum-of(@a, Int:D $b) { @a.push($b); @a.sum }
multi sub sum-of(@a, Str:D $b) { @a.elems ~ $b }
