use Test;

# push, append, unshift and prepend store natives in a native array, and refuse
# what is none (#23494).

plan 39;

{
    my int @i = 1;
    @i.push(<5>); @i.unshift(<6>); @i.append(<7>); @i.prepend(<8>);
    is @i.raku, "array[int].new(8, 6, 1, 5, 7)", "an allomorph is stored as its number";
    @i.push(True, False);
    is @i.tail(2).join(","), "1,0", "a Bool too";
}
{
    my num @n = 1e0;
    @n.push(<2e0>); @n.append(<3e0>);
    is @n.raku, "array[num].new(1e0, 2e0, 3e0)", "in a num array";
    my str @s = "a";
    @s.push(<2>); @s.append(<3>);
    is @s.raku, 'array[str].new("a", "2", "3")', "in a str array";
}

# Each row: the array's type, a first value, the refused value.
for (int, 1, "x"), (num, 1e0, 2), (str, "a", 2), (uint8, 1, "x") -> ($type, $first, $bad) {
    my $family = $type.^name.subst(/\d+$/, "");
    for <push unshift> -> $m {
        my @a := array[$type].new($first);
        throws-like { @a."$m"($bad) }, X::TypeCheck,
            message => "Type check failed in $m to $family array; expected {$type.^name} but got {$bad.^name} ({$bad.raku})",
            "$m of a wrong type to {$type.^name}";
        is @a.elems, 1, "... adds nothing";
    }
}
for <append prepend> -> $m {
    my int @i = 1;
    throws-like { @i."$m"("x") }, X::AdHoc,
        message => "This type cannot unbox to a native integer: P6opaque, Str", "$m of a wrong type";
    is @i.elems, 1, "... adds nothing";
}
for <push append unshift prepend> -> $m {
    my int @i = 1;
    throws-like { @i."$m"(2 ** 70) }, X::AdHoc,
        message => /"Cannot unbox 71 bit wide bigint into native integer"/, "$m of a too large integer";
    is @i.elems, 1, "... adds nothing";
}

{
    my int @i = 1;
    try @i.push(2, 3, "x");
    is @i, "1 2 3", "push keeps the values before a refused one";
    try @i.unshift(2, 3, "x");
    is @i, "1 2 3", "unshift adds none of them";
}
{
    my uint8 @u = 1;
    @u.push(300); @u.append(-1); @u.push(257, 258);
    is @u, "1 44 255 1 2", "a small width wraps";
}
class Holder { has int @.a; method add($x) { @!a.push($x) } }
{
    my $h = Holder.new;
    $h.add(<5>);
    is $h.a.raku, "array[int].new(5)", "an attribute";
    throws-like { $h.add("x") }, X::TypeCheck, "... refuses too";
}
sub add-to(@z) { @z.push(<9>) }
{
    my int @i = 1;
    add-to(@i);
    push(@i, <4>);
    is @i.raku, "array[int].new(1, 9, 4)", "through a parameter, and the sub form";
}
{
    my str @s;
    @s.push("a" but True);
    @s.append("b" but False, "c");
    is @s.raku, 'array[str].new("a", "b", "c")', "a string with a value mixed in";
}
