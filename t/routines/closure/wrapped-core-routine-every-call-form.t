use Test;

# A wrapper of a core method or operator runs for every form of the call
# (#23411), as in Rakudo.

plan 34;

sub wrapped($type, $name, &code) {
    my $calls = 0;
    my $method = $type.^lookup($name);
    my $handle = $method.wrap(method (|) { $calls++; callsame });
    my $value = code();
    $method.unwrap($handle);
    ($value, $calls)
}

# --- `push` on an array variable ---

is-deeply wrapped(Array, "push", { my @a; @a.push(3); @a }), ([3], 1), '@a.push';
is-deeply wrapped(Array, "push", { my @a; push @a, 3; @a }), ([3], 1), 'push @a';
is-deeply wrapped(Array, "push", { my @a; @a.push(3, 4); @a }), ([3, 4], 1), '@a.push of two values';
is-deeply wrapped(Array, "push", { my @a; @a.push(3).push(4); @a }), ([3, 4], 2), 'chained @a.push';
is-deeply wrapped(Array, "push", { my @a; @a.push($_) for ^3; @a }), ([0, 1, 2], 3), '@a.push in a loop';
is wrapped(Array, "push", { my @a; for ^3000 -> $i { @a.push($i) }; @a.elems }), (3000, 3000),
    '@a.push in a hot loop';
{
    my class A { has @.x; method m { @!x.push(1); self } }
    is-deeply wrapped(Array, "push", { A.new.m.x }), ([1], 1), '@!x.push';
}
{
    my @a;
    @a.push(1);
    my $method = Array.^lookup("push");
    my $calls = 0;
    my $handle = $method.wrap(method (|) { $calls++; callsame });
    @a.push(2);
    $method.unwrap($handle);
    @a.push(3);
    is-deeply @a, [1, 2, 3], 'the pushes before and after the wrap arrive, too';
    is $calls, 1, 'and only the one in between ran the wrapper';
}

# --- hyper calls and the all-candidates forms ---

is-deeply wrapped(Str, "lc", { <A B>>>.lc.List }), (("a", "b"), 2), '>>.lc';
is-deeply wrapped(Str, "lc", { ["A", "B"]».lc.List }), (("a", "b"), 2), '».lc of an array';
is-deeply wrapped(Str, "lc", { <A B>>>.?lc.List }), (("a", "b"), 2), '>>.?lc';
{
    my $h = Str.^lookup("lc").wrap(method { "x" });
    is-deeply ("A".+lc).List, ("x", "x"), '.+lc';
    is-deeply ("A".*lc).List, ("x", "x"), '.*lc';
    Str.^lookup("lc").unwrap($h);
    is-deeply ("A".+lc).List, ("a", "a"), '.+lc after unwrap';
}

# --- the routine of the same name ---

is-deeply wrapped(Str, "uc", { uc("a") }), ("A", 1), 'uc($x)';
is-deeply wrapped(Str, "uc", { (eager <a b>.map(&uc)).List }), (("A", "B"), 2), '.map(&uc)';
is-deeply wrapped(Hash, "keys", { my %h = a => 1; keys(%h).List }), (("a",), 1), 'keys %h';
is-deeply wrapped(Str, "substr", { substr("abc", 1, 1) }), ("b", 1), 'substr($s, 1, 1)';
is-deeply wrapped(Str, "split", { split(",", "a,b").List }), (("a", "b"), 1), 'split(",", $s)';
is-deeply wrapped(Str, "comb", { comb(/./, "ab").List }), (("a", "b"), 1), 'comb(/./, $s)';
is-deeply wrapped(List, "grep", { grep(* > 1, 1, 2, 3).List }), ((2, 3), 1), 'grep(&f, 1, 2, 3)';
is-deeply wrapped(List, "first", { first(* > 1, (1, 2)) }), (2, 1), 'first(&f, @list)';
is-deeply wrapped(List, "join", { join("-", 1, 2) })[0], "1-2", 'join("-", 1, 2)';
is-deeply wrapped(Array, "pop", { my @a = 1, 2; (pop(@a), @a.elems) }), ((2, 1), 1), 'pop @a';
is-deeply wrapped(Array, "shift", { my @a = 1, 2; (shift(@a), @a.elems) }), ((1, 1), 1), 'shift @a';
{
    my $h = Str.^lookup("uc").wrap(method { callsame() ~ "!" });
    my $w = &uc.wrap(-> | { "S" ~ callsame });
    is uc("a"), "SA!", 'a wrapped routine calls the wrapped method';
    &uc.unwrap($w);
    Str.^lookup("uc").unwrap($h);
}
{
    my $h = Str.^lookup("uc").wrap(method { "wrapped" });
    {
        my sub uc($) { "mine" }
        is uc("a"), "mine", 'a routine of the program is another one';
    }
    Str.^lookup("uc").unwrap($h);
}

# --- `+@a` ---

{
    my $h = Array.^lookup("elems").wrap(method { 9 });
    my @a = 1, 2;
    is-deeply (elems(@a), @a.elems, +@a), (9, 9, 9), 'elems, .elems and +@a';
    Array.^lookup("elems").unwrap($h);
    is +@a, 2, '+@a after unwrap';
}

# --- `-$x` ---

{
    my $x = 3;
    my @a = 1, 2;
    my $h = &prefix:<->.wrap(-> | { 42 });
    is -$x, 42, '-$x';
    is -($x + 1), 42, '-($x + 1)';
    is-deeply (-«@a).List, (42, 42), '-«@a';
    &prefix:<->.unwrap($h);
    is -$x, -3, '-$x after unwrap';
}
