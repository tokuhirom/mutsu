use Test;

# What a block of .grep or .first stores into an element that was deleted or never assigned is in the array.

plan 13;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my @a = 1, 2, 3; @a[1]:delete; @a.grep({ $_++; True }); out @a;
    is @out.join('~'), '[2 1 4]', 'my @a = 1, 2, 3; @a[1]:delete; @a.grep({ $_++; True }); say @a';
}

{
    @out = ();
    my @a = 1, 2, 3; @a[1]:delete; @a.grep({ $_++; True }); out @a[1]:exists;
    is @out.join('~'), 'True', 'my @a = 1, 2, 3; @a[1]:delete; @a.grep({ $_++; True }); say @a[1]:exists';
}

{
    @out = ();
    my @a = 1, 2, 3; @a[1]:delete; my @r := @a.grep({ True }).List; out @a[1]:exists; @r[1] = 9; out @a; out @a[1]:exists;
    is @out.join('~'), 'False~[1 9 3]~True', 'my @a = 1, 2, 3; @a[1]:delete; my @r := @a.grep({ True }).List; say @a[1]:exists; @r[1] = 9; say @a;';
}

{
    @out = ();
    my @a; @a[2] = 1; @a.grep({ $_ //= 7; True }); out @a; out @a[0]:exists;
    is @out.join('~'), '[7 7 1]~True', 'my @a; @a[2] = 1; @a.grep({ $_ //= 7; True }); say @a; say @a[0]:exists';
}

{
    @out = ();
    my @a; @a[2] = 1; @a.grep({ $_ //= 7; False }); out @a; out @a[0]:exists;
    is @out.join('~'), '[7 7 1]~True', 'my @a; @a[2] = 1; @a.grep({ $_ //= 7; False }); say @a; say @a[0]:exists';
}

{
    @out = ();
    my @a; @a[2] = 1; $_++ for @a.grep({ True }); out @a;
    is @out.join('~'), '[1 1 2]', 'my @a; @a[2] = 1; $_++ for @a.grep({ True }); say @a';
}

{
    @out = ();
    my @a; @a[2] = 1; @a.grep({ $_ = 5 }, :k).eager; out @a;
    is @out.join('~'), '[5 5 5]', 'my @a; @a[2] = 1; @a.grep({ $_ = 5 }, :k).eager; say @a';
}

{
    @out = ();
    my @a; @a[2] = 1; @a.first({ $_ = 5 }); out @a;
    is @out.join('~'), '[5 (Any) 1]', 'my @a; @a[2] = 1; @a.first({ $_ = 5 }); say @a';
}

{
    @out = ();
    my @a; @a[2] = 1; @a.first({ $_++; False }); out @a;
    is @out.join('~'), '[1 1 2]', 'my @a; @a[2] = 1; @a.first({ $_++; False }); say @a';
}

{
    @out = ();
    my Int @a; @a[2] = 1; @a.grep({ $_++; True }); out @a; out @a[0]:exists;
    is @out.join('~'), '[1 1 2]~True', 'my Int @a; @a[2] = 1; @a.grep({ $_++; True }); say @a; say @a[0]:exists';
}

{
    @out = ();
    my @a is default(4); @a[2] = 1; @a.grep({ $_++; True }); out @a; out @a[0]:exists;
    is @out.join('~'), '[5 5 2]~True', 'my @a is default(4); @a[2] = 1; @a.grep({ $_++; True }); say @a; say @a[0]:exists';
}

{
    @out = ();
    my @a = 1,2,3; @a[1]:delete; @a.grep(-> $x is rw { $x++; True }); out @a;
    is @out.join('~'), '[2 1 4]', 'my @a = 1,2,3; @a[1]:delete; @a.grep(-> $x is rw { $x++; True }); say @a';
}

{
    @out = ();
    my @a = 1,2,3; @a[1]:delete; @a.grep(-> $x is rw { $x = Nil; True }); out @a;
    is @out.join('~'), '[(Any) (Any) (Any)]', 'my @a = 1,2,3; @a[1]:delete; @a.grep(-> $x is rw { $x = Nil; True }); say @a';
}
