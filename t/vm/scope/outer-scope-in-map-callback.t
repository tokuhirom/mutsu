use Test;

# The block of a `.map`, `.grep` or `.first` counts `OUTER::` from the scopes it
# was written in, and its `$_` is the element, however the loop runs it (#24539).
plan 27;

my $u = 6;

{
    my $x = 3;
    is-deeply (1..2).map({ my $x = 4; $OUTER::x }).List, (3, 3), '$OUTER::x in .map';
    is-deeply (1..2).grep({ my $x = 4; $OUTER::x == 3 }).List, (1, 2), '... in .grep';
    is (1..2).first({ my $x = 4; $OUTER::x == 3 && $_ == 2 }), 2, '... in .first';
    is-deeply (1..4).map(-> $a, $b { my $x = 4; $OUTER::x + $a + $b }).List, (6, 10),
        '... with parameters';
    is-deeply (1..2).map({ my $x = 4; (1..2).map({ my $x = 5; $OUTER::x + $OUTER::OUTER::x }).eager }).List,
        ((7, 7), (7, 7)), '... in a nested .map';
    is-deeply (1..2).map({ my $u = 4; $UNIT::u }).List, (6, 6), '$UNIT:: in .map';
    is-deeply (1..3).map({ my $x = 4; last if $_ == 3; $OUTER::x }).List, (3, 3), '... with last';
}

{
    my $x = 3;
    my @r = (1..2).map: { my $x = 4; $OUTER::x = $_ };
    is $x, 2, 'a store to $OUTER::x in .map';
}

{
    my @x = 3,;
    (1..2).map({ my @x = 4,; @OUTER::x.push: $_ }).eager;
    is-deeply @x, [3, 1, 2], '@OUTER::x.push in .map';
}

{
    my @a = 1, 2;
    @a.map({ my &b = &?BLOCK; $_ += 3 }).eager;
    is-deeply @a, [4, 5], '$_ += in a .map block that names &?BLOCK';
    @a.map({ my &b = &?BLOCK; $_ .= succ; 1 }).eager;
    is-deeply @a, [5, 6], '$_ .= method';
    @a.map({ my &b = &?BLOCK; $_++; next }).eager;
    is-deeply @a, [6, 7], '... and with next after the write';
    @a.map({ my &b = &?BLOCK; for 1, 2 -> $z { $_ += $z } }).eager;
    is-deeply @a, [9, 10], '... from a nested loop';
    @a.map({ my &b = &?BLOCK; $_ += 1; my @z = 3; @z.map({ $_ += 1 }).eager }).eager;
    is-deeply @a, [10, 11], '... with a nested .map that writes its own $_';
    @a.map({ sub g { 3 }; $_ -= g }).eager;
    is-deeply @a, [7, 8], '... in a block with a sub of its own';
}

{
    my @a = 1, 2;
    is-deeply @a.grep({ my &b = &?BLOCK; $_ += 3; $_ > 4 }).List, (5,),
        '.grep answers what the block left in $_';
    is-deeply @a, [4, 5], '... and the elements have it';
    my @c = @a.map({ my &b = &?BLOCK; my $k = $_; -> { $k } });
    is-deeply @c.map({ .() }).List, (4, 5), 'a closure of each call keeps its own value';
    my @r = @a.map({ my &b = &?BLOCK; $_ });
    @r[0]++;
    is-deeply @a, [4, 5], 'the result is not the element';
    dies-ok { (1, 2).grep({ my &b = &?BLOCK; $_ = 3 }).eager }, 'an element of a literal list is read-only';
}

{
    my %h = a => 1;
    {
        my %h = a => 5;
        %OUTER::h<b>++;
        ++%OUTER::h<c>;
        %OUTER::h<d>--;
        is-deeply %h, %(a => 5), 'the inner hash is untouched';
        %OUTER::h<a>:delete;
        is-deeply %h, %(a => 5), '... by :delete too';
    }
    is-deeply %h, %(b => 1, c => 1, d => -1), '%OUTER::h<k>++ and :delete reach the outer hash';
    (1..2).map({ my %h; %OUTER::h<b>++ }).eager;
    is %h<b>, 3, '... in .map';
    sub f { my %h; %OUTER::h<b>++ }
    f;
    is %h<b>, 4, '... in a sub';
}

{
    my $x = { a => 1 };
    { my $x; $OUTER::x<b>++; $OUTER::x<a>:delete }
    is-deeply $x, { b => 1 }, '$OUTER::x<k>++ and :delete';
    my @x = 1, 2;
    { my @x = 5; @OUTER::x[0]++ }
    is-deeply @x, [2, 2], '@OUTER::x[0]++';
}
