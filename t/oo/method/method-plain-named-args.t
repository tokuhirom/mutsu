use Test;

# What a method's plain named parameter takes, call after call from one site:
# the memoized call must check each value as the first one was checked.

plan 22;

class F {
    method one($a, :$ds) { $ds // "none" }
    method filled($a, :$ds = 7) { $ds }
    method typed($a, Int :$n = 1) { $n }
    method defined-only(Int:D :$n = 1) { $n }
    method required(:$k!) { $k }
    method two(:$x = 1, :$y = 2) { "$x $y" }
    method alias(:tol(:$tolerance) = 3) { $tolerance }
    method copy(:$c is copy = 0) { $c++; $c }
    method rest(:$a, *%r) { "{$a // '-'} {%r.keys.sort.join(',')}" }
}
my $f = F.new;

my $ds = 5;
is (^3).map({ $f.one(1, :$ds) }).join(','), '5,5,5', 'a variable by its own name';
is (^3).map({ $f.one(1) }).join(','), 'none,none,none', 'left out, no default';
is (^3).map({ $f.filled(1) }).join(','), '7,7,7', 'left out, a default';
is (^3).map({ $f.filled(1, ds => $_) }).join(','), '0,1,2', 'a value each time';

my @seen;
for 1, "two", 3, 4.5, Int -> $v {
    @seen.push: (try $f.typed(1, n => $v)) // ($! ?? 'refused' !! 'undefined');
}
is @seen.join(','), '1,refused,3,refused,undefined', 'one site, values of many types';

@seen = ();
for 1, Int, 3 -> $v {
    @seen.push: (try $f.defined-only(n => $v)) // 'refused';
}
is @seen.join(','), '1,refused,3', 'a :D parameter refuses the type object';

my $n = 1;
@seen = ();
for ^3 { @seen.push: $f.typed(0, :$n); $n++ }
is @seen.join(','), '1,2,3', 'a variable that changes between calls';

$n = 1;
@seen = ();
for ^3 {
    @seen.push: (try $f.typed(0, :$n)) // 'refused';
    $n = $_ == 0 ?? 'x' !! 9;
}
is @seen.join(','), '1,refused,9', 'a variable whose type changes between calls';

is $f.required(k => 1), 1, 'a required one';
dies-ok { $f.required }, 'a required one left out';
dies-ok { for ^2 { $_ ?? $f.required !! $f.required(k => 1) } }, '... after a call that gave it';

is $f.two(y => 5), '1 5', 'the second alone';
is $f.two(y => 5, x => 4), '4 5', 'both, in the other order';
is $f.two(|%(x => 8)), '8 2', 'from a flattened hash';

is $f.alias, 3, 'an alias left out';
is $f.alias(tol => 1), 1, 'an alias by its outer name';
is $f.alias(tolerance => 2), 2, 'an alias by its inner name';

my $c = 5;
is $f.copy(:$c), 6, '`is copy` changes its own value';
is $c, 5, "... and not the caller's";

is $f.rest(a => 1, b => 2), '1 b', 'beside a slurpy';
is $f.rest(b => 2), '- b', 'a slurpy alone takes it';

my $p := Proxy.new(FETCH => { 11 }, STORE => -> $, $ { });
is $f.typed(0, n => $p), 11, 'a Proxy is read';
