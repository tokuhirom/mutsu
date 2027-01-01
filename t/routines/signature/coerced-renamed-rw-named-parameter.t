use Test;

# A renamed named parameter with is rw or is raw whose coercion converts the argument holds the new value, read-only (#26092).

plan 8;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my $c = "4"; sub f(Int() :b($q)! is rw) { try $q = 9; $q.raku }; out f(:b($c)); out $c.raku;
    is @out.join('~'), '4~"4"', 'my $c = "4"; sub f(Int() :b($q)! is rw) { try $q = 9; $q.raku }; say f(:b($c)); say $c.raku';
}

{
    @out = ();
    my $c = "4"; sub f(Int() :b($q)! is raw) { try $q = 9; $q.raku }; out f(:b($c)); out $c.raku;
    is @out.join('~'), '4~"4"', 'my $c = "4"; sub f(Int() :b($q)! is raw) { try $q = 9; $q.raku }; say f(:b($c)); say $c.raku';
}

{
    @out = ();
    my $c = 4; sub f(Int() :b($q)! is rw) { try $q = 9; $q.raku }; out f(:b($c)); out $c.raku;
    is @out.join('~'), '9~9', 'my $c = 4; sub f(Int() :b($q)! is rw) { try $q = 9; $q.raku }; say f(:b($c)); say $c.raku';
}

{
    @out = ();
    my $c = "4"; sub f(Int() :b(:$q)! is rw) { try $q = 9; $q.raku }; out f(:q($c)); out $c.raku;
    is @out.join('~'), '4~"4"', 'my $c = "4"; sub f(Int() :b(:$q)! is rw) { try $q = 9; $q.raku }; say f(:q($c)); say $c.raku';
}

{
    @out = ();
    my $c = "4"; my &f = -> Int() :b($q)! is rw { try $q = 9; $q.raku }; out f(:b($c)); out $c.raku;
    is @out.join('~'), '4~"4"', 'my $c = "4"; my &f = -> Int() :b($q)! is rw { try $q = 9; $q.raku }; say f(:b($c)); say $c.raku';
}

{
    @out = ();
    my $c = "4"; my class A { method f(Int() :b($q)! is rw) { try $q = 9; $q.raku } }; out A.f(:b($c)); out $c.raku;
    is @out.join('~'), '4~"4"', 'my $c = "4"; my class A { method f(Int() :b($q)! is rw) { try $q = 9; $q.raku } }; say A.f(:b($c)); ';
}

{
    @out = ();
    my $c = 4; sub f(Int() :b($q)! is rw) { $q = 9; $q }; out f(:b($c)); out $c.raku;
    is @out.join('~'), '9~9', 'my $c = 4; sub f(Int() :b($q)! is rw) { $q = 9; $q }; say f(:b($c)); say $c.raku';
}

{
    @out = ();
    my $c = 4; sub f(Int() :b(:$q)! is rw) { $q = 9; $q }; out f(:q($c)); out $c.raku;
    is @out.join('~'), '9~9', 'my $c = 4; sub f(Int() :b(:$q)! is rw) { $q = 9; $q }; say f(:q($c)); say $c.raku';
}
