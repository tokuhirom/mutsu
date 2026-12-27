use Test;

# What an object of a class with its own AT-POS or AT-KEY refuses, and what a
# subscript of an object that is one item stores.

plan 6;

sub message(&code) {
    code();
    'no exception';
    CATCH { default { return .message.lines.head } }
}

subtest 'elements of a class without DELETE-* or BIND-*' => {
    my class H does Associative { method AT-KEY($k) { 1 } }
    my class P does Positional  { method AT-POS($i) { 1 } }
    my $h = H.new;
    my $p = P.new;
    is message({ $h<a>:delete }), 'Can not remove values from a H', '{}:delete';
    is message({ $p[0]:delete }), 'Can not remove elements from a P', '[]:delete';
    dies-ok { $h<a> := 1 }, 'binding a key';
    dies-ok { $p[0] := 1 }, 'binding a position';
}

subtest 'a class with DELETE-KEY' => {
    my class H { method DELETE-KEY($k) { "d$k" } }
    my class I is H { }
    is I.new<a>:delete, 'da', 'an inherited DELETE-KEY is called';
    is (H.new<a b>:delete), <da db>, 'a slice calls it for each key';
}

subtest 'a store below an AT-KEY that hands out values' => {
    my class H does Associative { has %.h; method AT-KEY($k) { %!h{$k} } }
    my $o = H.new(h => { a => 1, c => { b => 1 }, l => [1, 2] });
    is message({ $o<z><b> = 1 }), "Cannot modify an immutable 'Any' type object", 'a missing key';
    is message({ $o<a>[0] = 5 }), 'Cannot modify an immutable Int (1)', 'a number';
    $o<c><b> = 2;
    is $o.h<c><b>, 2, 'a hash is changed';
    $o<l>[1] = 5;
    is-deeply $o.h<l>, [1, 5], 'so is an array';
}

subtest 'a store below an AT-KEY that hands out containers' => {
    my class R does Associative { has %.h; method AT-KEY($k) is raw { %!h{$k} } }
    my $r = R.new;
    $r<z><b> = 1;
    is $r.h<z><b>, 1, 'is raw';
    my class D does Associative { has %.h handles <AT-KEY EXISTS-KEY> }
    my $d = D.new;
    $d<z><b> = 1;
    is $d.h<z><b>, 1, 'handles';
}

subtest 'an object that is one item' => {
    my class P { }
    my $a = P.new; $a[0] = 5;
    is $a, 5, '[0]';
    my $b = P.new; $b[*-1] = 5;
    is $b, 5, '[*-1]';
    my $c = P.new; $c[0;0] = 5;
    is $c, 5, '[0;0]';
    my \o = P.new;
    is message({ o[0] = 5 }), 'Cannot modify an immutable P (P.new)', 'a name without a container';
}

subtest 'a variable bound to a value' => {
    my $x := 5;
    is message({ $x[0] = 6 }), 'Cannot modify an immutable Int (5)', '[0]';
    is message({ $x[*-1] = 6 }), 'Cannot modify an immutable Int (5)', '[*-1]';
    is message({ $x = 6 }), 'Cannot assign to an immutable value', 'the variable itself';
}
