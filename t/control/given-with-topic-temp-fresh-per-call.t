use Test;

# A `with` condition temp and a `given`/`with` topic slot belong to one
# activation: a recursive call opens its own, empty, and never starts from
# its caller's (#8673).

plan 4;

sub f(\n) {
    with n {
        $_ > 0 ?? f($_ - 1) ~ ":$_" !! "0"
    }
}
is f(3), '0:1:2:3', 'recursion through with';

sub g($n) {
    given $n {
        when 0 { 'z' }
        default { g($n - 1) ~ $_ }
    }
}
is g(3), 'z123', 'recursion through given';

sub h(\v) {
    without v { return 'undef' }
    with v -> $x { $x ~ (v > 0 ?? h(v - 1) !! h(Any)) }
}
is h(2), '210undef', 'with and without temps across recursive calls';

sub k(\o) {
    with o {
        given $_ * 2 { o > 1 ?? k(o - 1) ~ ",$_" !! "$_" }
    }
}
is k(3), '2,4,6', 'nested given inside with, recursive';
