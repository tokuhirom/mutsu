use Test;

# Assignments to what a method of an Array or Hash answers, and elements of an
# Array or Hash with roles mixed in.

plan 25;

{
    my @a = 1..4;
    @a.splice(1, 2) = 5;
    is-deeply @a, [1, 4], 'the removed elements take the assignment, not the array';
    my $removed := (@a.splice(0, 1) = 8, 9);
    is-deeply $removed, [8, 9], '... and are the answer';
}
{
    my @a = 1, 2;
    @a.push(3) = 5;
    is-deeply @a, [5,], '@a.push(3) = 5 pushes, then assigns to @a';
    @a.append(3, 4) = 6, 7;
    is-deeply @a, [6, 7], '.append';
    @a.push(3).push(4) = 1, 2;
    is-deeply @a, [1, 2], 'a chain of pushes';
    @a.clone = 9;
    is-deeply @a, [1, 2], 'a clone is another array';
}
{
    my @a = [1, 2], [3];
    @a[0].push(4) = 9;
    is-deeply @a, [[9,], [3,]], 'through an element';
    my %h = a => 1;
    %h.push('c' => 2) = b => 2;
    is-deeply %h, {b => 2}, 'a hash';
    my Int @i = 1, 2;
    throws-like { @i.push(3) = 'x' }, X::TypeCheck::Assignment, 'the element type is checked';
}

{
    use MONKEY-TYPING;
    augment class Array { method augmented-second is rw { self[1] } }
    augment class Hash { method augmented-entry($k) is rw { self{$k} } }
    my @a = 1, 2, 3;
    @a.augmented-second = 9;
    is-deeply @a, [1, 9, 3], 'an augmented `is rw` method of Array';
    @a.augmented-second++;
    is-deeply @a, [1, 10, 3], '... stepped';
    my %h = a => 1;
    %h.augmented-entry('a') = 5;
    is-deeply %h, {a => 5}, 'one with an argument, of Hash';
}

role Ends {
    method start is rw { self[0] }
    method at($i) is rw { self[$i] }
    method two is raw { self[0, 1] }
}
{
    my @a does Ends;
    @a = 1, 2, 3;
    @a.start = 8;
    is-deeply @a.List, (8, 2, 3), 'an `is rw` method of a role mixed into an array';
    @a.at(2) = 7;
    is-deeply @a.List, (8, 2, 7), '... with an argument';
    @a.two = 4, 5;
    is-deeply @a.List, (4, 5, 7), '... that answers a slice';
    my $held = [1, 2] but Ends;
    $held.start = 6;
    is-deeply $held.List, (6, 2), 'an array in a scalar';
    @a.push(1) = 3, 4;
    is-deeply @a.List, (3, 4), 'push of such an array';
}

role Plain { }
role Doubles { method AT-POS($i) { $i * 2 } }
{
    my $array = [1, 2] but Plain;
    my $bound := $array[0];
    $bound = 9;
    is-deeply $array.List, (9, 2), 'an element of a mixed array is bound';
    my $hash = {a => 1} but Plain;
    my $entry := $hash<a>;
    $entry = 9;
    is $hash<a>, 9, 'so is a value of a mixed hash';
    sub set(\s) { s = 5 }
    sub swap($a is rw, $b is rw) { ($a, $b) = ($b, $a) }
    my @a does Plain;
    @a[0] = 1;
    set(@a[0]);
    is @a[0], 5, 'an element passed to a raw parameter';
    @a[1] = 6;
    swap(@a[0], @a[1]);
    is-deeply @a.List, (6, 5), '... and to `is rw` ones';
}
{
    my @a does Doubles;
    my $bound := @a[3];
    is $bound, 6, "a role's own AT-POS answers a bind";
}

{
    my @a = 1;
    my @r = do for @a.values { @a.push(9) if @a < 4; $_ };
    is-deeply @r, [1, 9, 9, 9], 'a loop that gives its values goes on with what it pushed';
    my @b = 1;
    my @k = (for @b.kv -> $k, $v { @b.push(9) if @b < 4; $k });
    is-deeply @k, [0, 1, 2, 3], '... over .kv';
}

{
    sub f($x) { temp $x; 1 }
    dies-ok { f(1) }, 'temp of a read-only parameter';
}
