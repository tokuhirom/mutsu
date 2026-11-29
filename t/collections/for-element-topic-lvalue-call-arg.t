use Test;

# `for $m<list> { f(..., $_) = v }`: the topic handed to a routine is the
# current element, not the whole list the loop's staging source holds, and
# the call leaves the caller's `$_` alone (TOML::Thumb's `walk-key`).

plan 6;

sub w($p is rw, $c) { return-rw $p }

{
    my $d;
    my $cap = Map.new((kv => (1, 2),));
    my @seen;
    for $cap<kv> { w($d, $_) = 5; @seen.push: $_ }
    is-deeply @seen, [1, 2], 'each element is the topic, before and after the call';
    is $d, 5, 'the assignment went through the rw return';
}

{
    sub v($p is rw, $c) { $c }
    my $d;
    my $cap = Map.new((kv => <a b>,));
    my @got;
    for $cap<kv> { @got.push: v($d, $_) }
    is-deeply @got, [<a b>], 'a plain call receives the element';
}

grammar G {
    token TOP { <kv>* }
    token kv  { <key>+ % '.' ';' }
    token key { \w+ { make ~$/ } }
}

sub walk-key($ptr is rw, $cap) {
    for $cap<key> { $ptr := $ptr{ .made } }
    return-rw $ptr;
}

{
    my $m = G.parse('a.b;c;');
    my $data = {};
    my @names;
    for $m<kv> { walk-key($data, $_) = 1; @names.push: .^name }
    is-deeply $data, { a => { b => 1 }, c => 1 }, 'walk-key over Match captures';
    is-deeply @names, [<G G>], 'the topic is still each Match after the call';
}

{
    my $source = 1;
    given $source {
        sub first(:$x, :$y) { $x }
        is first(x => $_, y => ($_ = 43)), 43,
            'a given topic named argument still shares its source';
    }
}
