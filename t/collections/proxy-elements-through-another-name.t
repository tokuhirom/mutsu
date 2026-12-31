use Test;

plan 61;

# A variable bound to a Proxy, and any other name bound to that variable, stand
# for what the Proxy FETCHes: a store into an element lands there, and the
# Proxy stays in place.

my $held;
my $stored = 0;
sub mediated is rw {
    Proxy.new(FETCH => { $held }, STORE => -> $, $new { $stored++; $held = $new })
}

# Stores through a second name.
for
    ('=',            [1, 2],          { $^l[0] = 9 },                  [9, 2]),
    ('= past the end', [1, 2],        { $^l[3] = 9 },                  [1, 2, Any, 9]),
    ('+=',           [1, 2],          { $^l[1] += 4 },                 [1, 6]),
    ('++',           [1, 2],          { $^l[0]++ },                    [2, 2]),
    ('.=',           [1, 2],          { $^l[0] .= succ },              [2, 2]),
    ('//=',          [1, 2],          { $^l[2] //= 4 },                [1, 2, 4]),
    ('a slice',      [1, 2],          { $^l[0, 1] = 7, 8 },            [7, 8]),
    ('a list of elements', [1, 2],    { ($^l[0], $l[1]) = 7, 8 },      [7, 8]),
    ('from the end', [1, 2],          { $^l[*-1] = 9 },                [1, 9]),
    (':=',           [1, 2],          { $^l[0] := 9 },                 [9, 2]),
    (':delete',      [1, 2],          { $^l[1]:delete },               [1]),
    ('two levels',   [1, [2, 3]],     { $^l[1][0] = 9 },               [1, [9, 3]]),
    ('push',         [1, 2],          { $^l.push(3) },                 [1, 2, 3]),
    ('a key',        {a => 1},        { $^l<a> = 9 },                  {a => 9}),
    ('a new key',    {a => 1},        { $^l<b> = 9 },                  {a => 1, b => 9}),
    ('two keys',     {a => 1},        { $^l<a b> = 7, 8 },             {a => 7, b => 8})
    -> ($name, $start, &store, $result) {
    $held = $start;
    $stored = 0;
    my $first := mediated;
    my $second := $first;
    store($second);
    is-deeply $held, $result, "$name: what the Proxy holds";
    is $stored, 0, "$name: no STORE of the whole";
}

# The Proxy is still there afterwards.
{
    $held = [1, 2];
    my $first := mediated;
    my $second := $first;
    my $third := $second;
    $third[0] = 5;
    $stored = 0;
    $second = [7, 8];
    is $stored, 1, 'an assignment to the second name STOREs';
    is-deeply $first, [7, 8], 'the first name reads it';
    $third[1] = 9;
    is-deeply $held, [7, 9], 'a third name still reaches the elements';
}

# An assignment that answers a Proxy.
{
    class Holder { method px is rw { mediated } }
    sub five { 5 }
    $held = Any;
    my $bound := (Holder.new.px = [five(), 6]);
    $bound[0] = 18;
    is-deeply $held, [18, 6], 'the value of an assignment to a method, bound';
}

# Elements taken as containers.
sub by-term(\h) { h = 9 }
sub by-rw($h is rw) { $h = 9 }
for
    ('my $m :=',     { my $m := $^p[0]; $m = 9 }),
    ('my \m =',      { my \m = $^p[0]; m = 9 }),
    ('my $m := @$p[0]', { my $m := @$^p[0]; $m = 9 }),
    ('.AT-POS',      { my $m := $^p.AT-POS(0); $m = 9 }),
    ('.AT-POS =',    { $^p.AT-POS(0) = 9 }),
    ('\h',           { by-term($^p[0]) }),
    ('is rw',        { by-rw($^p[0]) }),
    ('a Capture',    { my $c = \($^p[0]); $c[0] = 9 }),
    ('a Pair',       { my $c = (k => $^p[0]); $c.value = 9 }),
    ('for',          { $_ = 9 for $^p[0] }),
    ('an element bound', { my @l; @l[0] := $^p[0]; @l[0] = 9 }),
    ('cas',          { cas($^p[0], { 9 }) })
    -> ($name, &store) {
    $held = [1, 2];
    my $p := mediated;
    store($p);
    is-deeply $held, [9, 2], "an element through $name";
}
{
    $held = [1, 2];
    my $p := mediated;
    my $m := $p[3];
    is $held.elems, 2, 'binding a missing element creates nothing';
    $m = 9;
    is-deeply $held, [1, 2, Any, 9], '... until it is assigned';
}
{
    $held = {a => 1};
    my $p := mediated;
    my $m := $p<a>;
    $m = 9;
    is-deeply $held, {a => 9}, 'the value of a key';
    $p.AT-KEY("a") = 8;
    is-deeply $held, {a => 8}, '.AT-KEY =';
    $held = {a => 1};
    $p.AT-KEY("a") = 7;
    is-deeply $held, {a => 7}, '.AT-KEY = of an element nothing is bound to';
    $p.AT-KEY("b") = 6;
    is-deeply $held, {a => 7, b => 6}, '.AT-KEY = of a missing key';
}

# Loops over the elements.
for
    ('@$p',     -> $p is raw { for @$p { $_ = 9 } }),
    ('$p[]',    -> $p is raw { for $p[] { $_ = 9 } }),
    ('$p<>',    -> $p is raw { for $p<> { $_ = 9 } }),
    ('$p.list', -> $p is raw { for $p.list { $_ = 9 } }),
    ('$p.values', -> $p is raw { for $p.values { $_ = 9 } }),
    ('|$p',     -> $p is raw { for |$p { $_ = 9 } }),
    ('$p[0, 1]', -> $p is raw { for $p[0, 1] { $_ = 9 } })
    -> ($name, &walk) {
    $held = [1, 2];
    walk(mediated);
    is-deeply $held, [9, 9], "for $name";
}
