use Test;

# A method called in a loop with an `Array`/`Hash` argument -- into a plain
# `@a`/`%h` parameter or a `$x` one -- takes the planned (lean) call once the
# call site warms up (#15688). Each binding keeps rakudo's semantics on every
# call: the parameter is the caller's container (a whole assignment to an
# `@a` parameter reaches the caller too), and a typed container keeps its
# element type.
# Expected values are the `raku` (v2026.11) output.

plan 14;

class C {
    method hpush(%h, $k) { %h{$k} = $k.chars; %h.elems }
    method apush(@a, $v) { @a.push($v); @a.elems }
    method spush($x, $v) { $x.push($v); $x.elems }
    method skey($x, $k) { $x{$k} = 1; $x.elems }
    method what($x) { $x.WHAT.^name ~ '/' ~ $x.VAR.^name }
    method hwhat(%h) { %h.WHAT.^name ~ '/' ~ %h.VAR.^name }
    method reassign(@a) { @a = 1, 2 }
    method self-chain(%h) is raw { self.hwhat(%h) }
}

my $c = C.new;

my %h;
my $n = 0;
$n = $c.hpush(%h, "k$_") for ^20;
is $n, 20, '%h param: every call writes through to the caller hash';
is %h<k19>, 3, '... the last write landed';

my @a;
$n = $c.apush(@a, $_) for ^20;
is $n, 20, '@a param: every call pushes onto the caller array';
is @a[19], 19, '... the last push landed';

my @b;
$c.spush(@b, $_) for ^20;
is @b.elems, 20, '$x param bound to an Array: pushes reach the caller';

my %k;
$c.skey(%k, "x$_") for ^20;
is %k.elems, 20, '$x param bound to a Hash: stores reach the caller';

my @w = $c.what([1, 2]) xx 3;
is @w[2], 'Array/Scalar', '$x param keeps an itemized Array in a Scalar';
my $hw;
$hw = $c.hwhat(%h) for ^5;
is $hw, 'Hash/Hash', '%h param is the Hash itself';

my Str %typed;
my $err;
for ^5 {
    $c.hpush(%typed, "t$_");
    CATCH { default { $err = .^name; .resume } }
}
is $err, 'X::TypeCheck::Assignment', 'a typed Hash argument keeps its element type';

my Str @strs;
for ^5 {
    $c.spush(@strs, 1);
    CATCH { default { $err = .^name ~ '#2'; .resume } }
}
is $err, 'X::TypeCheck::Assignment#2', 'a typed Array into a $ param keeps its element type';

my @r = 1, 2, 3;
$c.reassign(@r) for ^5;
is @r.elems, 2, 'assigning to an @ parameter replaces the caller array';
is @r.join(','), '1,2', '... with the assigned values';

my $chained;
$chained = $c.self-chain(%h) for ^5;
is $chained, 'Hash/Hash', 'a %h parameter relayed to another method';

my %mixed;
$c.hpush(%mixed, 'a');
$c.hpush((a => 1).Hash, 'b') for ^3;
$c.hpush(%mixed, 'b');
is %mixed.keys.sort.join(','), 'a,b', 'a temporary Hash argument does not leak into the next call';
