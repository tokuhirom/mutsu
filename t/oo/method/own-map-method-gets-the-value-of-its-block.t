use v6;
use Test;

# The block a `.map` of an object's own gets answers its value, also where the
# call's result is stored or looped over (#24548).
plan 12;

my class Own {
    has $.item = { x => { a => 1 }, v => 3 };
    method grep(&) { self }
    method map(&f) { my \got = f($!item); (got.^name,) }
    method flatmap(&f) { self.map(&f) }
}
my $own = Own.new;

{
    my $r = $own.map({ .<x><a> });
    is-deeply $r, ('Int',), 'an element of an element';
    $r = $own.map({ $_ });
    is-deeply $r, ('Hash',), 'the topic';
    $r = $own.map(-> $x is rw { $x });
    is-deeply $r, ('Hash',), 'a writable parameter';
    $r = $own.map(*<v>);
    is-deeply $r, ('Int',), 'a curried subscript';
    $r = $own.grep({ True }).map({ .<v> });
    is-deeply $r, ('Int',), 'behind another method of its own';
    $r = $own.flatmap({ .<v> });
    is-deeply $r, ('Int',), '.flatmap';
}
{
    my @seen;
    @seen.push: $_ for $own.map({ .<v> });
    my %h = :$own;
    for %h<own>.map({ .<v> }) { @seen.push: $_ }
    is-deeply @seen, ['Int', 'Int'], 'in a for loop, from a variable and from an element';
}
{
    my $mixed = [1, 2] but role { method map(&f) { my \got = f([7, 8]); got.^name } };
    my $r = $mixed.map({ .[0] });
    is $r, 'Int', 'a .map mixed into an Array';
}
{
    my class Plain is Array { }
    my $list = Plain.new;
    $list.push: [1, 2];
    my $r = $list.map({ .[0] });
    $_++ for @$r;
    is $list[0][0], 2, 'an object with no .map of its own hands out containers';
}
{
    my $list = [[1, 2], [3, 4]];
    my @r;
    for $own, $list -> $source {
        my $r = $source.map({ .elems; $_ });
        @r.push: $r.head.^name;
    }
    is-deeply @r, ['Str', 'Array'], 'one call with both kinds of invocant';
    my $r = $list.map({ .[1] });
    $_ = 9 for @$r;
    is-deeply $list, [[1, 9], [3, 9]], 'a stored list writes the elements';
    for $list.map({ .[0] }) { $_ = 0 }
    is-deeply $list, [[0, 9], [0, 9]], 'and so does a loop';
}
