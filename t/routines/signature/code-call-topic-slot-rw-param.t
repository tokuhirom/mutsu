use Test;

# A code-object call (`.&g`, `$code($_)`) in a `for`/`given` body whose topic
# lives in a slot of its own (ADR-19613) binds an rw-capable parameter to the
# topic's container: the callee's write reaches the element or the given
# source, and a read-only topic value is still refused (ADR-19693 D1).

plan 12;

sub g(\s) { s = "X" }
sub r($s is rw) { $s = "R" }

{
    my @a = <a b>;
    for @a { .&g }
    is-deeply @a, [<X X>], '.&g in a for body writes the element';
}

{
    my @a = <a b>;
    for @a { .&r }
    is-deeply @a, [<R R>], '.&r in a for body writes the element';
}

{
    my $c = &g;
    my @a = <a b>;
    for @a { $c($_) }
    is-deeply @a, [<X X>], 'a code variable called on $_ writes the element';
}

{
    my @a = <a b>;
    my @seen;
    for @a { .&r; @seen.push($_) }
    is-deeply @seen, [<R R>], 'the topic sees the write after the call';
    is-deeply @a, [<R R>], '...and so does the source';
}

{
    my @a = 1, 2;
    for @a { .&r; $_ ~= '!' }
    is-deeply @a, ['R!', 'R!'], 'a later write to the topic composes with the call';
}

{
    my %h = a => 1;
    for %h.values { .&r }
    is-deeply %h, {a => 'R'}, '.&r over hash values writes the value';
}

{
    my $v = 'v';
    given $v { .&g }
    is $v, 'X', '.&g in a given body writes the source';
}

{
    my $w = 'w';
    given $w { .&r }
    is $w, 'R', '.&r in a given body writes the source';
}

throws-like { for (1, 2) { .&g } }, X::Assignment::RO,
    'a read-only for topic stays read-only through .&g';
throws-like { for (1, 2) { .&r } }, X::Parameter::RW,
    'an is rw parameter refuses a read-only for topic';
throws-like { given 5 { .&g } }, X::Assignment::RO,
    'a value topic stays read-only through .&g';
