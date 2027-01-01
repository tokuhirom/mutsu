use Test;

# The pairs of X=> and Z=> hold the container of a variable on their right
# (#25998).

plan 15;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my $v = 3; my @x = <k j> X=> $v; @x[0].value = 5; out $v;
    is @out.join('~'), '5', 'my $v = 3; my @x = <k j> X=> $v; @x[0].value = 5; say $v';
}

{
    @out = ();
    my $v = 3; my @x = <k j> Z=> ($v, $v); @x[0].value = 5; out $v;
    is @out.join('~'), '5', 'my $v = 3; my @x = <k j> Z=> ($v, $v); @x[0].value = 5; say $v';
}

{
    @out = ();
    my $v = 3; my %m is Map = <k j> X=> $v; %m<k> = 5; out $v;
    is @out.join('~'), '5', 'my $v = 3; my %m is Map = <k j> X=> $v; %m<k> = 5; say $v';
}

{
    @out = ();
    my $v = 3; my %h = <k j> X=> $v; %h<k> = 5; out $v, %h<j>;
    is @out.join('~'), '33', 'my $v = 3; my %h = <k j> X=> $v; %h<k> = 5; say $v, %h<j>';
}

{
    @out = ();
    my $v = 3; my @x = 1,2 X=> $v; $v = 9; out @x;
    is @out.join('~'), '[1 => 9 2 => 9]', 'my $v = 3; my @x = 1,2 X=> $v; $v = 9; say @x';
}

{
    @out = ();
    my $v = 3; my %h = 1,2 X=> $v; $v = 9; out %h<1>;
    is @out.join('~'), '3', 'my $v = 3; my %h = 1,2 X=> $v; $v = 9; say %h<1>';
}

{
    @out = ();
    my $v = [1,2]; out (<a b> X=> $v);
    is @out.join('~'), '(a => [1 2] b => [1 2])', 'my $v = [1,2]; say (<a b> X=> $v)';
}

{
    @out = ();
    my $v = [1,2]; out (<a b> Z=> $v);
    is @out.join('~'), '(a => [1 2])', 'my $v = [1,2]; say (<a b> Z=> $v)';
}

{
    @out = ();
    my $v = (1,2); out (<a b> Z=> $v), (<a b> X=> $v);
    is @out.join('~'), '(a => (1 2))(a => (1 2) b => (1 2))', 'my $v = (1,2); say (<a b> Z=> $v), (<a b> X=> $v)';
}

{
    @out = ();
    sub f($v) { <a b> X=> $v }; out f((1,2)); out f(3);
    is @out.join('~'), '(a => (1 2) b => (1 2))~(a => 3 b => 3)', 'sub f($v) { <a b> X=> $v }; say f((1,2)); say f(3)';
}

{
    @out = ();
    my $v = set(1); out (<a b> X=> $v);
    is @out.join('~'), '(a => Set(1) b => Set(1))', 'my $v = set(1); say (<a b> X=> $v)';
}

{
    @out = ();
    my $v; out (<a b> X=> $v);
    is @out.join('~'), '(a => (Any) b => (Any))', 'my $v; say (<a b> X=> $v)';
}

{
    @out = ();
    my @v = 1,2; out (<a b> X=> @v[0]);
    is @out.join('~'), '(a => 1 b => 1)', 'my @v = 1,2; say (<a b> X=> @v[0])';
}

{
    @out = ();
    my $v = 3; my %h = <a b> Z=> $v xx *; out %h.sort;
    is @out.join('~'), '(a => 3 b => 3)', 'my $v = 3; my %h = <a b> Z=> $v xx *; say %h.sort';
}

{
    @out = ();
    my $k = 'a'; my @x = $k X=> 3; $k = 'b'; out @x;
    is @out.join('~'), '[a => 3]', 'my $k = \'a\'; my @x = $k X=> 3; $k = \'b\'; say @x';
}
