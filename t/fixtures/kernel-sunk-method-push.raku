# `@a.push($v);` as a statement: the sunk method call's pop must not keep
# the loop out of a kernel.
my @a;
for 1 .. 20_000 -> $i {
    @a.push($i * 3 % 1000);
}
say @a.elems, ' ', @a[0], ' ', @a[*-1], ' ', [+] @a;
