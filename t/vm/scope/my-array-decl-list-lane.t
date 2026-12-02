use Test;

# `my @x = <list>` takes a direct lane when the array is a plain untyped
# lexical assigned a finite list of plain values (#19865). These pin what it
# must store, next to the shapes it has to leave to the general store.

plan 25;

sub split-join($s) {
    my @parts = $s.split(" ");
    @parts.join("-");
}
is split-join("a b c"), "a-b-c", 'a split result declared into an array';

sub each-call() {
    my @a = (1, 2, 3);
    @a.push(4);
    @a;
}
is-deeply each-call(), [1, 2, 3, 4], 'a fresh container per declaration';
is-deeply each-call(), [1, 2, 3, 4], 'the second call sees no state from the first';

sub fresh-in-loop() {
    my @kept;
    for ^3 -> $i {
        my @row = ($i, $i * 2);
        @kept.push(@row);
    }
    @kept;
}
is-deeply fresh-in-loop(), [[0, 0], [1, 2], [2, 4]], 'each iteration declares a new array';

sub method-calls-in-loop() {
    my @out;
    for ^3 -> $i {
        my @row = ($i, $i + 1);
        @row.push($i * 10);
        @out.push(@row.join(","));
        @out.push(@row.elems);
    }
    @out;
}
is-deeply method-calls-in-loop(), ["0,1,0", 3, "1,2,10", 3, "2,3,20", 3],
    'a declared array a method call reads and mutates by name, per iteration';

sub ref-push-then-mutate() {
    my @k;
    for ^2 -> $i {
        my @row = ($i,);
        @k.push(@row);
        @row.push(9);
    }
    @k;
}
is-deeply ref-push-then-mutate(), [[0, 9], [1, 9]],
    'a pushed array shares its container with the variable, per iteration';

my @shadow = (9,);
my @hold;
@hold.push(@shadow);
sub shadowing() {
    my @shadow = (1, 2);
    my @k;
    @k.push(@shadow);
    @k[0];
}
is-deeply shadowing(), $[1, 2], 'a reference push sees the inner array, not an outer one of its name';

sub itemized() {
    my @a = (1, [2, 3], 4);
    (@a.elems, @a[1].elems);
}
is-deeply itemized(), (3, 2), 'an inner array stays one element';

sub from-seq() {
    my @a = (1..4).map(* * 10);
    @a;
}
is-deeply from-seq(), [10, 20, 30, 40], 'a Seq is reified into the array';

sub var-name() {
    my @named = (1, 2);
    @named.VAR.name;
}
is var-name(), '@named', 'the container carries its variable name';

sub writable() {
    my @a = (1, 2, 3);
    @a[1] = 20;
    @a;
}
is-deeply writable(), [1, 20, 3], 'the elements are writable containers';

# Shapes the general store keeps.
sub with-nil() {
    my @a = (1, Nil, 3);
    @a[1].^name;
}
is with-nil(), 'Any', 'a Nil element decays to the element default';

sub typed() {
    my Int @a = (1, 2);
    @a.of.^name;
}
is typed(), 'Int', 'a typed array keeps its element type';

sub typed-rejects() {
    my Int @a = ('x',);
}
dies-ok { typed-rejects() }, 'a typed array still checks its elements';

sub shaped() {
    my @a[3] = (1, 2, 3);
    @a.shape;
}
is-deeply shaped(), (3,), 'a shaped declaration keeps its shape';

sub with-default() {
    my @a is default(7) = (1, Nil);
    @a[1];
}
is with-default(), 7, 'is default applies to a Nil element';

sub captured() {
    my @a = (1, 2);
    my $f = { @a.push(3); @a.elems };
    $f();
}
is captured(), 3, 'an array captured by a closure is shared with it';

sub self-ref() {
    my @a = (1, 2);
    @a = (0, @a);
    @a.elems;
}
is self-ref(), 2, 'an array assigned a list holding itself flattens it once';

sub state-array() {
    state @s = (1, 2);
    @s.push(3);
    @s.elems;
}
is state-array(), 3, 'a state array is initialized once';
is state-array(), 4, 'and keeps its contents';

my @top = (5, 6);
is-deeply @top, [5, 6], 'a mainline array';
is EVAL('@top.elems'), 2, 'a mainline array read by name';

sub dynamic() {
    my @*dyn = (1, 2);
    inner();
}
sub inner() { @*dyn.elems }
is dynamic(), 2, 'a dynamic array is visible to callees';

sub from-array() {
    my @src = (1, 2, 3);
    my @copy = @src;
    @copy.push(4);
    (@src.elems, @copy.elems);
}
is-deeply from-array(), (3, 4), 'a copy is a new container';

sub empty() {
    my @e = ();
    @e.elems;
}
is empty(), 0, 'an empty list';
