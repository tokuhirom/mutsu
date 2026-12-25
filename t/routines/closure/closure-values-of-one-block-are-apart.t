use Test;

# What is recorded on a code object (a wrapper, a role, a name) belongs to that
# object: every alias sees it, and another closure of the same block does not,
# whether or not anything was recorded on it before (#23858).

plan 16;

sub make($i) { sub ($x) { $x + $i } }

{
    my ($a, $b) = make(1), make(2);
    my $alias = $a;
    my $h = $a.wrap(sub ($x) { 100 + callsame });
    is $a(1), 102, 'a wrapped closure';
    is $alias(1), 102, 'an alias made before the wrap';
    is $b(1), 3, 'another closure of the block is not wrapped';
    $a.unwrap($h);
    is $alias(1), 2, 'unwrapped through the alias too';
}

{
    role Marked { method mark { 'marked' } }
    my ($a, $b) = make(1), make(2);
    my $alias = $a;
    $a does Marked;
    is $a.mark, 'marked', 'a role mixed into a closure';
    is $alias.mark, 'marked', 'is seen by its alias';
    nok $b ~~ Marked, 'and not by another closure';
    is $a(1), 2, 'which still runs';
}

{
    my $a = make(1);
    my $c = $a.clone;
    $a.wrap(sub ($x) { 'w' });
    is $a(1), 'w', 'the original is wrapped';
    is $c(1), 2, 'its clone is not';
    my $d = $a.clone;
    is $d(1), 'w', 'a clone made after the wrap is';
}

{
    my @c = (^3).map({ make($_) });
    is @c.map({ .WHICH }).unique.elems, 3, 'each closure is an object of its own';
    is @c.map({ .signature.raku }).unique.elems, 1, 'with one signature';
    is @c.map({ .file }).unique.elems, 1, 'and one file';
    ok @c[0].file.contains('closure-values-of-one-block-are-apart'), 'the file it is written in';
    is @c.map({ .line }).unique.elems, 1, 'and one line';
}
