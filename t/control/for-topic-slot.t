use Test;
use nqp;

# ADR-19613 D1: an implicit-topic `for` body that reads `$_` only through the
# compiler keeps its topic in a frame slot, holding the element's own cell
# when the element has one. These pin that the slot path agrees with rakudo
# on the alias (a callee writing through its parameter reaches the source),
# on read-only items, and on the outer `$_`.

plan 22;

sub sb(\o) { o = "w" }
sub rw($x is rw) { $x = "r" }
sub rd($x) { $x }

{
    my @a = 1, 2, 3;
    for @a { sb($_) }
    is @a.join(","), 'w,w,w', 'a sigilless callee writes through an array element';
    for @a { rw($_) }
    is @a.join(","), 'r,r,r', 'an is rw callee writes through an array element';
}

{
    my %h = a => 1, b => 2;
    for %h.values { sb($_) }
    is %h.sort.map(*.value).join(","), 'w,w', 'through %h.values';
    my @r = 1, 2;
    for @r.reverse { sb($_) }
    is @r.join(","), 'w,w', 'through @r.reverse';
}

{
    my @b = 1, 2;
    for @b.list { sb($_) }
    is @b.join(","), 'w,w', 'through @b.list';
}

{
    my $s = "x";
    for $s { sb($_) }
    is $s, 'w', 'through a scalar source';
    my ($p, $q) = 1, 2;
    for ($p, $q) { sb($_) }
    is "$p $q", 'w w', 'through a list of variables';
    my $ar = [1, 2];
    for @$ar { sb($_) }
    is $ar.join(","), 'w,w', 'through @$ar';
}

throws-like { for (1, 2) { sb($_) } }, X::Assignment::RO,
    'a literal list item is read-only to a sigilless callee';

{
    $_ = "outer";
    my @a = 1, 2;
    my @seen;
    for @a { @seen.push(rd($_)) }
    is $_, 'outer', 'the outer $_ is back after the loop';
    is @seen.join(","), '1,2', 'the loop read its items';
    for @a { last if $_ == 2; @seen.push(.Str) }
    is $_, 'outer', 'the outer $_ is back after last';
    try { for @a { die "x" if $_ == 2 } }
    is $_, 'outer', 'the outer $_ is back after an exception';
}

# The JSON::Fast `pretty-associative` / `pretty-positional` shapes.
{
    my str @out;
    sub jsonify(\obj) {
        with obj {
            if nqp::istype($_, Positional) {
                nqp::push_s(@out, '[');
                for obj.list { jsonify($_); nqp::push_s(@out, ',') }
                nqp::push_s(@out, ']');
            }
            elsif nqp::istype($_, Associative) {
                my \pairs := obj.sort(*.key);
                for pairs { nqp::push_s(@out, .key.Str); nqp::push_s(@out, ':'); jsonify(.value) }
            }
            else { nqp::push_s(@out, .Str) }
        }
    }
    jsonify({ a => [1, 2], b => { c => 3 } });
    is @out.join, 'a:[1,2,]b:c:3', 'jsonify-shaped loops';
}

# A slot-closed given inside the loop, and an env-path given (with `when`).
{
    my @a = 'a', 'b';
    my @r;
    for @a { given .uc { @r.push($_ ~ "!") } ; @r.push($_) }
    is @r.join(","), 'A!,a,B!,b', 'a nested given sees its own topic';
    @r = ();
    for @a { given .uc { when 'A' { @r.push("is-a") }; default { @r.push($_) } }; @r.push($_) }
    is @r.join(","), 'is-a,a,B,b', 'a nested env-path given';
}

# A body outside the allow-list (a closure) keeps the env topic.
{
    my @a = 1, 2;
    my @c;
    for @a { @c.push({ $_ * 10 }) }
    is @c.map({ .() }).join(","), '10,20', 'a closure in the body captures each topic';
    for @a { $_ *= 3 }
    is @a.join(","), '3,6', 'a direct write keeps the env path';
}

# A callee reading the caller's topic by run-time name.
{
    sub peek() { CALLERS::('$_') }
    my @seen;
    for <p q> { @seen.push(peek()) }
    is @seen.join(","), 'p,q', 'CALLERS::($_) sees the loop topic';
}

# A callee binding its caller's `$_` by name reaches the slot (#17453).
{
    sub cb($v) { CALLER::<$_> := $v; 1 }
    my @seen;
    for 1, 2 { cb(8); @seen.push($_) }
    is @seen.join(","), '8,8', 'CALLER::<$_> := from a callee rebinds the loop topic';
    my $x = 1;
    @seen = ();
    given $x { cb(9); @seen.push($_) }
    is @seen.join(","), '9', 'and a slot-closed given topic';
}

# Readonly-ness follows the item, item by item.
{
    my @a = 1, 2;
    my @r;
    for @a { @r.push(.VAR.^name) }
    for <x y> { @r.push(.VAR.^name) }
    is @r.join(","), 'Scalar,Scalar,Str,Str', 'an array element is a Scalar, a literal item is not';
}
