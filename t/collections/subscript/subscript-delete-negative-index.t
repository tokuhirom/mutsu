use Test;

# A negative index dies only where a row is there to delete from (#25998).

plan 9;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my @a=1,2; out (@a[(); -1]:delete).raku;
    is @out.join('~'), '()', 'my @a=1,2; say (@a[(); -1]:delete).raku';
}

{
    @out = ();
    my @a=1,2; out (@a[5; -5]:delete).raku;
    is @out.join('~'), 'Nil', 'my @a=1,2; say (@a[5; -5]:delete).raku';
}

{
    @out = ();
    my @a=[1,2],[3,4]; try { out (@a[0; -5]:delete).raku }; out $!.^name;
    is @out.join('~'), 'X::OutOfRange', 'my @a=[1,2],[3,4]; try { say (@a[0; -5]:delete).raku }; say $!.^name';
}

{
    @out = ();
    my @a=[1,2],[3,4]; try { out (@a[5; 0]:delete).raku }; out $!.^name;
    is @out.join('~'), 'Nil~Nil', 'my @a=[1,2],[3,4]; try { say (@a[5; 0]:delete).raku }; say $!.^name';
}

{
    @out = ();
    my @a=[1,2],[3,4]; try { out (@a[5,6; -1]:delete).raku }; out $!.^name;
    is @out.join('~'), '(Nil, Nil)~Nil', 'my @a=[1,2],[3,4]; try { say (@a[5,6; -1]:delete).raku }; say $!.^name';
}

{
    @out = ();
    my @a=[1,2],[3,4]; try { out (@a[0,5; 0]:delete).raku }; out $!.^name;
    is @out.join('~'), '(1, Nil)~Nil', 'my @a=[1,2],[3,4]; try { say (@a[0,5; 0]:delete).raku }; say $!.^name';
}

{
    @out = ();
    my @a=[1,2],[3,4]; try { out (@a[1; 5; -1]:delete).raku }; out $!.^name;
    is @out.join('~'), 'Nil~Nil', 'my @a=[1,2],[3,4]; try { say (@a[1; 5; -1]:delete).raku }; say $!.^name';
}

{
    @out = ();
    my @a=[1,2],[3,4]; try { out (@a[(); 0]:delete).raku }; out $!.^name;
    is @out.join('~'), '()~Nil', 'my @a=[1,2],[3,4]; try { say (@a[(); 0]:delete).raku }; say $!.^name';
}

{
    @out = ();
    my @a; try { out (@a[0; -1]:delete).raku }; out $!.^name;
    is @out.join('~'), 'Nil~Nil', 'my @a; try { say (@a[0; -1]:delete).raku }; say $!.^name';
}
