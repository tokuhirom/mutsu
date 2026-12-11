use Test;

# A nested `my sub` called from its declaring routine, from itself or from a
# sibling binds the free variables of the activation that declared it --
# the static link -- however deep the dynamic call chain is (#20411).

plan 7;

# Siblings calling each other, as JSON::Fast's `jsonify` and `pretty-*` do.
sub render(\obj, $indent) {
    my str @out;
    my $depth = 0;
    sub list-of(\items) {
        $depth++;
        @out.push('[');
        item($_) for items.list;
        @out.push(']');
        $depth--;
    }
    sub item(\x) {
        if x ~~ Positional { list-of(x) }
        else { @out.push($indent x $depth ~ x) }
    }
    item(obj);
    @out.join(',');
}
is render([1, [2, [3]], 4], '.'), '[,.1,[,..2,[,...3,],],.4,]',
    'siblings and self-recursion share the declaring activation';
is render([5, [6]], '-'), '[,-5,[,--6,],]',
    'a second activation binds its own variables';

# The declaring routine recurses: each level's nested sub reads its own level,
# also after a deeper level has returned.
sub level($n) {
    my @seen;
    sub note-it($what) { @seen.push("$n:$what") }
    sub inner() { note-it('a'); level($n - 1) if $n > 0; note-it('b') }
    inner();
    @seen.join(' ');
}
is level(2), '2:a 2:b', 'a recursive activation does not leak into the outer one';

# A closure made in one activation and called in another still reaches the
# activation it closes over.
sub outer-act($tag, &cb?) {
    my $mine = $tag;
    sub show() { $mine }
    sub relay() { show() }
    return cb() if &cb;
    outer-act('inner', { relay() });
}
is outer-act('outer'), 'outer', 'a closure calls through its own activation';

# A sibling's write is what the other sibling reads.
sub counter() {
    my $total = 0;
    sub add($x) { $total += $x; report() }
    sub report() { $total }
    add(2);
    add(3);
}
is counter(), 5, 'siblings write and read one cell';

# An escaped nested sub keeps the activation that declared it.
sub maker($v) {
    my $kept = $v;
    sub get() { $kept }
    sub via() { get() }
    &via;
}
my &first = maker('one');
my &second = maker('two');
is first() ~ second(), 'onetwo', 'escaped subs keep their own activation';

# A rebinding in the declaring routine is seen by a sibling chain.
sub rebinder() {
    my @a = 1, 2;
    sub tail-of() { @a[*-1] }
    sub ask() { tail-of() }
    @a := [7, 8, 9];
    ask();
}
is rebinder(), 9, 'a rebound variable is seen through the static link';
