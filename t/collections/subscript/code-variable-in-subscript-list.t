use Test;

# Code in a variable as one of several indices (`@a[&i, 0]`, `@a[($i, 0)]`)
# is called with the number of elements, and as an item of a list it is
# called where a bare code object is (`.reduce`, `o`).

plan 32;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my $i = * - 1; my @b = 1,2,3; @b[($i, 0)] = 7, 8; out @b; @b[$i, 0] = 9, 10; out @b; @b[$i] = 0; out @b;
    is @out.join('~'), '[8 2 7]~[10 2 9]~[10 2 0]', 'my $i = * - 1; my @b = 1,2,3; @b[($i, 0)] = 7, 8; say @b; @b[$i, 0] = 9, 10; say @b; @b[$i] = 0; say';
}

{
    @out = ();
    my $i = * - 1; my @b = 1,2,3; out @b[$i, 0]:kv; out @b[$i, 0]:p; out @b[$i,0]:k; out @b[$i,0]:v;
    is @out.join('~'), '(2 3 0 1)~(2 => 3 0 => 1)~(2 0)~(3 1)', 'my $i = * - 1; my @b = 1,2,3; say @b[$i, 0]:kv; say @b[$i, 0]:p; say @b[$i,0]:k; say @b[$i,0]:v';
}

{
    @out = ();
    my $i = * - 1; my @b = 1,2,3; @b[($i, 0)]:delete; out @b;
    is @out.join('~'), '[(Any) 2]', 'my $i = * - 1; my @b = 1,2,3; @b[($i, 0)]:delete; say @b';
}

{
    @out = ();
    my $i = * - 1; my @b[3] = 1,2,3; @b[($i, 0)] = 7,8; out @b;
    is @out.join('~'), '[8 2 7]', 'my $i = * - 1; my @b[3] = 1,2,3; @b[($i, 0)] = 7,8; say @b';
}

{
    @out = ();
    my $i = * - 1; my @b = [1,2],[3,4]; @b[$i;($i,0)] = 9,8; out @b; out @b[($i,0);$i]; out @b[($i,0);0]:exists; out @b[($i,0);0]:kv;
    is @out.join('~'), '[[1 2] [8 9]]~(9 2)~(True True)~((1 0) 8 (0 0) 1)', 'my $i = * - 1; my @b = [1,2],[3,4]; @b[$i;($i,0)] = 9,8; say @b; say @b[($i,0);$i]; say @b[($i,0);0]';
}

{
    @out = ();
    my @i = * - 1, 0; my @b = 1,2,3; @b[@i] = 7,8; out @b; out @b[@i]:kv; out @b[@i]:exists; out @b[@i]:delete; out @b;
    is @out.join('~'), '[8 2 7]~(2 7 0 8)~(True True)~(7 8)~[(Any) 2]', 'my @i = * - 1, 0; my @b = 1,2,3; @b[@i] = 7,8; say @b; say @b[@i]:kv; say @b[@i]:exists; say @b[@i]:';
}

{
    @out = ();
    my $i = * - 1; my $b = [1,2,3]; $b[$i,0] = 7,8; out $b; $b[$i,0] »+=» 1; out $b; $b[($i,0)]++ if 0; my ($x,$y) = $b[$i,0]; out $x;
    is @out.join('~'), '[8 2 7]~[9 2 8]~8', 'my $i = * - 1; my $b = [1,2,3]; $b[$i,0] = 7,8; say $b; $b[$i,0] »+=» 1; say $b; $b[($i,0)]++ if 0; ';
}

{
    @out = ();
    my $i = * - 1; my @b = 1,2,3; for @b[$i,0] { $_++ }; out @b; @b[$i,0] = @b[0,$i]; out @b; out @b[$i,0].map({$_++}); out @b;
    is @out.join('~'), '[2 2 4]~[4 2 2]~(2 4)~[5 2 3]', 'my $i = * - 1; my @b = 1,2,3; for @b[$i,0] { $_++ }; say @b; @b[$i,0] = @b[0,$i]; say @b; say @b[$i,';
}

{
    @out = ();
    my &i = * - 1; my @b = 1,2,3; for @b[&i,0] { $_++ }; out @b; @b[&i,0] = @b[0,&i]; out @b; out @b[&i,0].map({$_++}); out @b;
    is @out.join('~'), '[2 2 4]~[4 2 2]~(2 4)~[5 2 3]', 'my &i = * - 1; my @b = 1,2,3; for @b[&i,0] { $_++ }; say @b; @b[&i,0] = @b[0,&i]; say @b; say @b[&i,';
}

{
    @out = ();
    my &i = * - 1; my @b = 1,2,3; out @b[&i, 0]:p; out @b[&i,0]:k; out @b[&i,0]:v; out @b[&i,0]:!exists; out @b[&i,0]:exists:kv; out @b[&i,0]:exists:delete; out @b;
    is @out.join('~'), '(2 => 3 0 => 1)~(2 0)~(3 1)~(False False)~(2 True 0 True)~(True True)~[(Any) 2]', 'my &i = * - 1; my @b = 1,2,3; say @b[&i, 0]:p; say @b[&i,0]:k; say @b[&i,0]:v; say @b[&i,0]:!exists;';
}

{
    @out = ();
    my &i = * - 1; my $b = [1,2,3]; $b[&i,0] = 7,8; out $b; $b[&i,0] »+=» 1; out $b; my ($x,$y) = $b[&i,0]; out $x; $b[&i]++; out $b; $b[&i] += 3; out $b;
    is @out.join('~'), '[8 2 7]~[9 2 8]~8~[9 2 9]~[9 2 12]', 'my &i = * - 1; my $b = [1,2,3]; $b[&i,0] = 7,8; say $b; $b[&i,0] »+=» 1; say $b; my ($x,$y) = $b[&i,';
}

{
    @out = ();
    my &i = * - 1; my @b = [1,2],[3,4]; @b[&i;(&i,0)] = 9,8; out @b; out @b[(&i,0);&i]; out @b[(&i,0);0]:exists; out @b[(&i,0);0]:kv; @b[1][&i,0] = 5,6; out @b;
    is @out.join('~'), '[[1 2] [8 9]]~(9 2)~(True True)~((1 0) 8 (0 0) 1)~[[1 2] [6 5]]', 'my &i = * - 1; my @b = [1,2],[3,4]; @b[&i;(&i,0)] = 9,8; say @b; say @b[(&i,0);&i]; say @b[(&i,0);0]';
}

{
    @out = ();
    my &i = * - 1; my @b = 1,2,3; my @c := @b[&i,0]; @c[0] = 9; out @b; (@b[&i,0]) = 4,5; out @b; my $b = buf8.new(1,2,3); out $b[&i,0]; $b[&i] = 4; out $b; out "ab c".words[&i,0]; out (1..9)[&i,0]; out (1..3).Seq[&i,0];
    is @out.join('~'), '[1 2 9]~[5 2 4]~(3 1)~Buf[uint8]:0x<01 02 04>~(c ab)~(9 1)~(3 1)', 'my &i = * - 1; my @b = 1,2,3; my @c := @b[&i,0]; @c[0] = 9; say @b; (@b[&i,0]) = 4,5; say @b; my $b ';
}

{
    @out = ();
    my &i = * - 1; my class A { has @.x }; my $o = A.new(x=>[1,2,3]); out $o.x[&i,0]; $o.x[&i,0] = 5,6; out $o.x; $o.x[&i] = 0; out $o.x; my @e; out @e[&i,0] if 0; my $h = {a=>[1,2]}; $h<a>[&i,0] = 8,9; out $h;
    is @out.join('~'), '(3 1)~[6 2 5]~[6 2 0]~{a => [9 8]}', 'my &i = * - 1; my class A { has @.x }; my $o = A.new(x=>[1,2,3]); say $o.x[&i,0]; $o.x[&i,0] = 5,6; ';
}

{
    @out = ();
    my &i = * - 1; my @b[2;2] = (1,2),(3,4); out @b[&i;&i]; out @b[(&i,0);0]; @b[&i;(&i,0)] = 9,8; out @b;
    is @out.join('~'), '(4)~(3 1)~[[1 2]
 [8 9]]', 'my &i = * - 1; my @b[2;2] = (1,2),(3,4); say @b[&i;&i]; say @b[(&i,0);0]; @b[&i;(&i,0)] = 9,8; say @';
}

{
    @out = ();
    my &i = * - 1; my $b = [[1,2],[3,4]]; $b[1][&i,0] = 5,6; out $b; $b[&i][&i,0] = 7,8; out $b; my @i = &i, 0; $b[1][@i] = 1,2; out $b;
    is @out.join('~'), '[[1 2] [6 5]]~[[1 2] [8 7]]~[[1 2] [2 1]]', 'my &i = * - 1; my $b = [[1,2],[3,4]]; $b[1][&i,0] = 5,6; say $b; $b[&i][&i,0] = 7,8; say $b; my @i =';
}

{
    @out = ();
    my &i = * - 1; my $b = [[1,2],[3,4]]; $b[&i,0;&i] = 5,6; out $b; out $b[*;&i]; out $b[*;(&i,0)]; out $b[&i,0;0]:delete; out $b;
    is @out.join('~'), '[[1 6] [3 5]]~(6 5)~(6 1 5 3)~(3 1)~[[(Any) 6] [(Any) 5]]', 'my &i = * - 1; my $b = [[1,2],[3,4]]; $b[&i,0;&i] = 5,6; say $b; say $b[*;&i]; say $b[*;(&i,0)]; say';
}

{
    @out = ();
    my &r = { 0..1 }; my @b = 1,2,3; out @b[(&r, 2)]; out @b[&r, 2]; my &q = { 0, 1 }; out @b[&q]; out @b[&q, 2];
    is @out.join('~'), '((1 2) 3)~((1 2) 3)~(1 2)~((1 2) 3)', 'my &r = { 0..1 }; my @b = 1,2,3; say @b[(&r, 2)]; say @b[&r, 2]; my &q = { 0, 1 }; say @b[&q]; say @';
}

{
    @out = ();
    my &i = * - 1; my %h = a => [1,2,3]; out %h<a>[&i, 0]; %h<a>[&i, 0]:delete; out %h; out %h<a>[&i,0]:exists; %h<b>[&i, 0] = 1, 2 if 0; my %c{Any}; %c{&i} = 1; out %c{&i}:exists; out %c{(&i,1)}:exists;
    is @out.join('~'), '(3 1)~{a => [(Any) 2]}~(True False)~True~(True False)', 'my &i = * - 1; my %h = a => [1,2,3]; say %h<a>[&i, 0]; %h<a>[&i, 0]:delete; say %h; say %h<a>[&i,0]:';
}

{
    @out = ();
    my &i = * - 1; my @b = 1,2,3; (@b[&i], @b[0]) = (@b[0], @b[&i]); out @b; @b[&i,0].=reverse if 0; my $s = (&i, 0); out @b[$s] if 0; out @b[@$s]; out @b[|$s]; out @b[$s.list];
    is @out.join('~'), '[3 2 1]~(1 3)~(1 3)~(1 3)', 'my &i = * - 1; my @b = 1,2,3; (@b[&i], @b[0]) = (@b[0], @b[&i]); say @b; @b[&i,0].=reverse if 0; my ';
}

{
    @out = ();
    my &i = * - 1; my int @b = 1,2,3; out @b[&i,0]; @b[&i,0] = 7,8; out @b; @b[&i]++; out @b; my $c = (1,2,3); out $c[&i,0]:k; out "abc".comb[&i,0]:p;
    is @out.join('~'), '[3 1]~[8 2 7]~[8 2 8]~(2 0)~(2 => c 0 => a)', 'my &i = * - 1; my int @b = 1,2,3; say @b[&i,0]; @b[&i,0] = 7,8; say @b; @b[&i]++; say @b; my $c = (1';
}

{
    @out = ();
    my &f = { False }; out (True, True, True, &f).reduce(&infix:<&&>);
    is @out.join('~'), 'False', 'my &f = { False }; say (True, True, True, &f).reduce(&infix:<&&>)';
}

{
    @out = ();
    my &f = { False }; out (True, &f, True).reduce(&infix:<&&>);
    is @out.join('~'), 'False', 'my &f = { False }; say (True, &f, True).reduce(&infix:<&&>)';
}

{
    @out = ();
    my &f = { False }; out ((True, &f), (&f, True))».reduce(&infix:<&&>);
    is @out.join('~'), '(False True)', 'my &f = { False }; say ((True, &f), (&f, True))».reduce(&infix:<&&>)';
}

{
    @out = ();
    my &f = { False }; out (&f, True).reduce(&infix:<&&>);
    is @out.join('~'), 'True', 'my &f = { False }; say (&f, True).reduce(&infix:<&&>)';
}

{
    @out = ();
    my &f = { 3 }; my @r = 0, &f; out @r.reduce(&infix:<||>);
    is @out.join('~'), '3', 'my &f = { 3 }; my @r = 0, &f; say @r.reduce(&infix:<||>)';
}

{
    @out = ();
    my &f = { 3 }; my @r = 0, &f; out @r.reduce(&infix:<//>);
    is @out.join('~'), '0', 'my &f = { 3 }; my @r = 0, &f; say @r.reduce(&infix:<//>)';
}

{
    @out = ();
    my &f = { 3 }; out (0, &f).produce(&infix:<||>).list.gist.chars > 2;
    is @out.join('~'), 'True', 'my &f = { 3 }; say (0, &f).produce(&infix:<||>).list.gist.chars > 2';
}

{
    @out = ();
    my &f = * + 1; out (1,2).map(&f); out ((1,2), &f).reduce({ $^a.map($^b) });
    is @out.join('~'), '(2 3)~(2 3)', 'my &f = * + 1; say (1,2).map(&f); say ((1,2), &f).reduce({ $^a.map($^b) })';
}

{
    @out = ();
    my &f = * + 1; my &g = * * 2; out (&f, &g).reduce(&infix:<o>)(5);
    is @out.join('~'), '11', 'my &f = * + 1; my &g = * * 2; say (&f, &g).reduce(&infix:<o>)(5)';
}

{
    @out = ();
    my &f = * + 1; my &g = * * 2; out ((&f, &g).reduce: { $^a o $^b })(5);
    is @out.join('~'), '11', 'my &f = * + 1; my &g = * * 2; say ((&f, &g).reduce: { $^a o $^b })(5)';
}

{
    @out = ();
    my &f = -> $x, $y { $x - $y }; out (&f,)[0].cando(\(1,2)).elems; out (5,3).reduce(&f); out (1..4).produce(&f); out (1..4).rotor(2).map(&f);
    is @out.join('~'), '1~2~(1 -1 -4 -8)~(0)', 'my &f = -> $x, $y { $x - $y }; say (&f,)[0].cando(\\(1,2)).elems; say (5,3).reduce(&f); say (1..4).pr';
}
