use Test;

# A compound assignment to a call runs the call once and stores into the container it returned

plan 130;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my $v = 1; my $s = sub ($x) is rw { $v }; $s(1) [+]= 3; out $v;
    is @out.join('~'), '4', 'my $v = 1; my $s = sub ($x) is rw { $v }; $s(1) [+]= 3; say $v';
}

{
    @out = ();
    my $v = 1; my $s = sub ($x) is rw { $v }; out ($s(1) [+]= 3); out $v;
    is @out.join('~'), '4~4', 'my $v = 1; my $s = sub ($x) is rw { $v }; say ($s(1) [+]= 3); say $v';
}

{
    @out = ();
    my $v = 1; my $s = sub ($x) is rw { $v }; out $s(1) [+]= 3; out $v;
    is @out.join('~'), '4~4', 'my $v = 1; my $s = sub ($x) is rw { $v }; say $s(1) [+]= 3; say $v';
}

{
    @out = ();
    my $v = 1; my $s = sub ($x) is rw { $v }; my $z = $s(1) [+]= 3; out $v, $z;
    is @out.join('~'), '44', 'my $v = 1; my $s = sub ($x) is rw { $v }; my $z = $s(1) [+]= 3; say $v, $z';
}

{
    @out = ();
    my $v = 1; my $s = sub ($x) is rw { $v }; $s(1) [R-]= 3; out $v;
    is @out.join('~'), '2', 'my $v = 1; my $s = sub ($x) is rw { $v }; $s(1) [R-]= 3; say $v';
}

{
    @out = ();
    my $v = 1; my $s = sub ($x) is rw { $v }; $s(1) [[+]]= 3; out $v;
    is @out.join('~'), '4', 'my $v = 1; my $s = sub ($x) is rw { $v }; $s(1) [[+]]= 3; say $v';
}

{
    @out = ();
    my $v = 1; my $s = sub ($x) is rw { $v }; $s(1) [max]= 3; out $v;
    is @out.join('~'), '3', 'my $v = 1; my $s = sub ($x) is rw { $v }; $s(1) [max]= 3; say $v';
}

{
    @out = ();
    my $v = 1; my $s = sub ($x) is rw { $v }; $s.(1) [+]= 3; out $v;
    is @out.join('~'), '4', 'my $v = 1; my $s = sub ($x) is rw { $v }; $s.(1) [+]= 3; say $v';
}

{
    @out = ();
    my $v = "a"; my &f = sub ($x) is rw { $v }; &f(1) [R~]= "s"; out $v;
    is @out.join('~'), 'sa', 'my $v = "a"; my &f = sub ($x) is rw { $v }; &f(1) [R~]= "s"; say $v';
}

{
    @out = ();
    my $v = "a"; my &f = sub (*%n) is rw { $v }; my %n = a => 1; &f.(|%n) [~]= "s"; out $v;
    is @out.join('~'), 'as', 'my $v = "a"; my &f = sub (*%n) is rw { $v }; my %n = a => 1; &f.(|%n) [~]= "s"; say $v';
}

{
    @out = ();
    my $v = "a"; my &f = sub ($x) is rw { $v }; &f.assuming(1)() [~]= "s"; out $v;
    is @out.join('~'), 'as', 'my $v = "a"; my &f = sub ($x) is rw { $v }; &f.assuming(1)() [~]= "s"; say $v';
}

{
    @out = ();
    my %h; my $v = 1; %h<a> = sub ($x) is rw { $v }; %h<a>(1) [+]= 2; out $v;
    is @out.join('~'), '3', 'my %h; my $v = 1; %h<a> = sub ($x) is rw { $v }; %h<a>(1) [+]= 2; say $v';
}

{
    @out = ();
    my $v; my $s = sub () is rw { $v }; $s() [//]= 2; $s() [||]= 3; $s() [&&]= 4; out $v;
    is @out.join('~'), '4', 'my $v; my $s = sub () is rw { $v }; $s() [//]= 2; $s() [||]= 3; $s() [&&]= 4; say $v';
}

{
    @out = ();
    my $v = 5; my $s = sub () is rw { $v }; if $s() [-]= 5 { out "y" } else { out "n" }; out $v;
    is @out.join('~'), 'n~0', 'my $v = 5; my $s = sub () is rw { $v }; if $s() [-]= 5 { say "y" } else { say "n" }; say $v';
}

{
    @out = ();
    my $v = 5; my $s = sub () is rw { $v }; my @l = 1, $s() [-]= 2; out @l, $v;
    is @out.join('~'), '[1 3]3', 'my $v = 5; my $s = sub () is rw { $v }; my @l = 1, $s() [-]= 2; say @l, $v';
}

{
    @out = ();
    my $v = 5; my $s = sub () is rw { $v }; out $s() [+] 2;
    is @out.join('~'), '7', 'my $v = 5; my $s = sub () is rw { $v }; say $s() [+] 2';
}

{
    @out = ();
    my $n = 0; my $v = 5; my $s = sub () is rw { $n++; $v }; $s() [+]= 2; out $n, $v;
    is @out.join('~'), '17', 'my $n = 0; my $v = 5; my $s = sub () is rw { $n++; $v }; $s() [+]= 2; say $n, $v';
}

{
    @out = ();
    my @a = 1,2; my $s = sub () { @a }; $s() [+]= 3 for 1; out @a;
    is @out.join('~'), '[5]', 'my @a = 1,2; my $s = sub () { @a }; $s() [+]= 3 for 1; say @a';
}

{
    @out = ();
    my $v=5; my $s=sub ($x) is rw {$v}; { temp $s(1) = 3; out $v }; out $v;
    is @out.join('~'), '3~5', 'my $v=5; my $s=sub ($x) is rw {$v}; { temp $s(1) = 3; say $v }; say $v';
}

{
    @out = ();
    my $v=5; my $s=sub ($x) is rw {$v}; { temp $s(1); $v = 3; out $v }; out $v;
    is @out.join('~'), '3~5', 'my $v=5; my $s=sub ($x) is rw {$v}; { temp $s(1); $v = 3; say $v }; say $v';
}

{
    @out = ();
    my $v=5; sub f($x) is rw {$v}; { temp f(1) = 3; out $v }; out $v;
    is @out.join('~'), '3~5', 'my $v=5; sub f($x) is rw {$v}; { temp f(1) = 3; say $v }; say $v';
}

{
    @out = ();
    my $v=5; my $s=sub ($x) is rw {$v}; { temp ($s(1)) = 3; out $v }; out $v;
    is @out.join('~'), '3~5', 'my $v=5; my $s=sub ($x) is rw {$v}; { temp ($s(1)) = 3; say $v }; say $v';
}

{
    @out = ();
    my $v=5; my $s=sub () is rw {$v}; { temp $s() += 3; out $v }; out $v;
    is @out.join('~'), '8~5', 'my $v=5; my $s=sub () is rw {$v}; { temp $s() += 3; say $v }; say $v';
}

{
    @out = ();
    my $v=5; my &s=sub () is rw {$v}; { temp &s() = 3; out $v }; out $v;
    is @out.join('~'), '3~5', 'my $v=5; my &s=sub () is rw {$v}; { temp &s() = 3; say $v }; say $v';
}

{
    @out = ();
    my $v=5; my $s=sub () is rw {$v}; { temp $s.() = 3; out $v }; out $v;
    is @out.join('~'), '3~5', 'my $v=5; my $s=sub () is rw {$v}; { temp $s.() = 3; say $v }; say $v';
}

{
    @out = ();
    my $v=5; { temp $($v) = 3; out $v }; out $v;
    is @out.join('~'), '3~5', 'my $v=5; { temp $($v) = 3; say $v }; say $v';
}

{
    @out = ();
    my $v=5; my %h; %h<a>=sub () is rw {$v}; { temp %h<a>() = 3; out $v }; out $v;
    is @out.join('~'), '3~5', 'my $v=5; my %h; %h<a>=sub () is rw {$v}; { temp %h<a>() = 3; say $v }; say $v';
}

{
    @out = ();
    my @v=5,6; my $s=sub () {@v}; { temp $s()[0] = 3; out @v }; out @v;
    is @out.join('~'), '[3 6]~[5 6]', 'my @v=5,6; my $s=sub () {@v}; { temp $s()[0] = 3; say @v }; say @v';
}

{
    @out = ();
    my $v=5; my $s=sub () is rw {$v}; { let $s() = 3; out $v; False }; out $v;
    is @out.join('~'), '3~3', 'my $v=5; my $s=sub () is rw {$v}; { let $s() = 3; say $v; False }; say $v';
}

{
    @out = ();
    my $v=5; my $s=sub () is rw {$v}; sub z { temp $s() = 3; out $v }; z; out $v;
    is @out.join('~'), '3~5', 'my $v=5; my $s=sub () is rw {$v}; sub z { temp $s() = 3; say $v }; z; say $v';
}

{
    @out = ();
    my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) [R-]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 -2', 'my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) [R-]= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) [-]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 2', 'my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) [-]= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) mod= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 2', 'my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) mod= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) [mod]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 2', 'my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) [mod]= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) %%= 5; out $n, " ", $v.raku;
    is @out.join('~'), '1 Bool::True', 'my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) %%= 5; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) =>= 2; out $n, " ", $v.raku;
    is @out.join('~'), '1 5 => 2', 'my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) =>= 2; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) X+= 1; out $n, " ", $v.raku;
    is @out.join('~'), '1 6', 'my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) X+= 1; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) Z+= 1; out $n, " ", $v.raku;
    is @out.join('~'), '1 6', 'my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) Z+= 1; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) X= 7; out $n, " ", $v.raku;
    is @out.join('~'), '1 7', 'my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) X= 7; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) andthen= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 3', 'my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) andthen= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) [R//]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 3', 'my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) [R//]= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) R//= 3; out $n, " ", $v.raku;
    is @out.join('~'), '0 5', 'my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) R//= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    sub infix:<foo>($a,$b) { $a*10+$b }; my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) foo= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 53', 'sub infix:<foo>($a,$b) { $a*10+$b }; my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) foo=';
}

{
    @out = ();
    sub infix:<foo>($a,$b) { $a*10+$b }; my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) [foo]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 53', 'sub infix:<foo>($a,$b) { $a*10+$b }; my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) [foo';
}

{
    @out = ();
    my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) min= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 3', 'my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) min= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) S-= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 2', 'my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) S-= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) [R[-]]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 -2', 'my $n=0; my $v=5; my $s=sub ($x) is rw { $n++; $v }; $s(1) [R[-]]= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) [R-]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 -2', 'my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) [R-]= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) [-]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 2', 'my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) [-]= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) mod= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 2', 'my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) mod= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) [mod]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 2', 'my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) [mod]= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) %%= 5; out $n, " ", $v.raku;
    is @out.join('~'), '1 Bool::True', 'my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) %%= 5; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) =>= 2; out $n, " ", $v.raku;
    is @out.join('~'), '1 5 => 2', 'my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) =>= 2; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) X+= 1; out $n, " ", $v.raku;
    is @out.join('~'), '1 6', 'my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) X+= 1; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) Z+= 1; out $n, " ", $v.raku;
    is @out.join('~'), '1 6', 'my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) Z+= 1; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) X= 7; out $n, " ", $v.raku;
    is @out.join('~'), '1 7', 'my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) X= 7; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) andthen= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 3', 'my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) andthen= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) [R//]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 3', 'my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) [R//]= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) R//= 3; out $n, " ", $v.raku;
    is @out.join('~'), '0 5', 'my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) R//= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    sub infix:<foo>($a,$b) { $a*10+$b }; my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) foo= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 53', 'sub infix:<foo>($a,$b) { $a*10+$b }; my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) foo= 3; sa';
}

{
    @out = ();
    sub infix:<foo>($a,$b) { $a*10+$b }; my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) [foo]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 53', 'sub infix:<foo>($a,$b) { $a*10+$b }; my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) [foo]= 3; ';
}

{
    @out = ();
    my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) min= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 3', 'my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) min= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) S-= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 2', 'my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) S-= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) [R[-]]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 -2', 'my $n=0; my $v=5; sub f($x) is rw { $n++; $v }; f(1) [R[-]]= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) [R-]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 -2', 'my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) [R-]= 3; say ';
}

{
    @out = ();
    my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) [-]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 2', 'my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) [-]= 3; say $';
}

{
    @out = ();
    my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) mod= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 2', 'my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) mod= 3; say $';
}

{
    @out = ();
    my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) [mod]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 2', 'my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) [mod]= 3; say';
}

{
    @out = ();
    my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) %%= 5; out $n, " ", $v.raku;
    is @out.join('~'), '1 Bool::True', 'my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) %%= 5; say $n';
}

{
    @out = ();
    my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) =>= 2; out $n, " ", $v.raku;
    is @out.join('~'), '1 5 => 2', 'my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) =>= 2; say $n';
}

{
    @out = ();
    my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) X+= 1; out $n, " ", $v.raku;
    is @out.join('~'), '1 6', 'my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) X+= 1; say $n';
}

{
    @out = ();
    my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) Z+= 1; out $n, " ", $v.raku;
    is @out.join('~'), '1 6', 'my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) Z+= 1; say $n';
}

{
    @out = ();
    my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) X= 7; out $n, " ", $v.raku;
    is @out.join('~'), '1 7', 'my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) X= 7; say $n,';
}

{
    @out = ();
    my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) andthen= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 3', 'my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) andthen= 3; s';
}

{
    @out = ();
    my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) [R//]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 3', 'my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) [R//]= 3; say';
}

{
    @out = ();
    my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) R//= 3; out $n, " ", $v.raku;
    is @out.join('~'), '0 5', 'my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) R//= 3; say $';
}

{
    @out = ();
    sub infix:<foo>($a,$b) { $a*10+$b }; my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) foo= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 53', 'sub infix:<foo>($a,$b) { $a*10+$b }; my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } ';
}

{
    @out = ();
    sub infix:<foo>($a,$b) { $a*10+$b }; my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) [foo]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 53', 'sub infix:<foo>($a,$b) { $a*10+$b }; my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } ';
}

{
    @out = ();
    my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) min= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 3', 'my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) min= 3; say $';
}

{
    @out = ();
    my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) S-= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 2', 'my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) S-= 3; say $n';
}

{
    @out = ();
    my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) [R[-]]= 3; out $n, " ", $v.raku;
    is @out.join('~'), '1 -2', 'my $n=0; my $v=5; my class C { method m($x) is rw { $n++; $v } }; my $o=C.new; $o.m(1) [R[-]]= 3; sa';
}

{
    @out = ();
    my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a [R-]= 3; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 5-2', 'my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a [R-]= 3; say $n, " ", $v.rak';
}

{
    @out = ();
    my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a [-]= 3; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 52', 'my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a [-]= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a mod= 3; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 52', 'my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a mod= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a [mod]= 3; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 52', 'my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a [mod]= 3; say $n, " ", $v.ra';
}

{
    @out = ();
    my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a %%= 5; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 5Bool::True', 'my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a %%= 5; say $n, " ", $v.raku,';
}

{
    @out = ();
    my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a =>= 2; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 55 => 2', 'my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a =>= 2; say $n, " ", $v.raku,';
}

{
    @out = ();
    my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a X+= 1; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 56', 'my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a X+= 1; say $n, " ", $v.raku,';
}

{
    @out = ();
    my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a Z+= 1; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 56', 'my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a Z+= 1; say $n, " ", $v.raku,';
}

{
    @out = ();
    my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a X= 7; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 57', 'my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a X= 7; say $n, " ", $v.raku, ';
}

{
    @out = ();
    my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a andthen= 3; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 53', 'my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a andthen= 3; say $n, " ", $v.';
}

{
    @out = ();
    my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a [R//]= 3; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 53', 'my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a [R//]= 3; say $n, " ", $v.ra';
}

{
    @out = ();
    my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a R//= 3; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 55', 'my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a R//= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    sub infix:<foo>($a,$b) { $a*10+$b }; my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a foo= 3; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 553', 'sub infix:<foo>($a,$b) { $a*10+$b }; my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.ne';
}

{
    @out = ();
    sub infix:<foo>($a,$b) { $a*10+$b }; my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a [foo]= 3; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 553', 'sub infix:<foo>($a,$b) { $a*10+$b }; my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.ne';
}

{
    @out = ();
    my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a min= 3; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 53', 'my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a min= 3; say $n, " ", $v.raku';
}

{
    @out = ();
    my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a S-= 3; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 52', 'my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a S-= 3; say $n, " ", $v.raku,';
}

{
    @out = ();
    my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a [R[-]]= 3; out $n, " ", $v.raku, $o.a.raku;
    is @out.join('~'), '0 5-2', 'my class C { has $.a is rw = 5; }; my $n=0; my $v=5; my $o=C.new;  $o.a [R[-]]= 3; say $n, " ", $v.r';
}

{
    @out = ();
    my $n=0; my @v=5,6; my $s=sub ($x) { $n++; @v }; $s(1) [R-]= 3; out $n, " ", @v.raku;
    is @out.join('~'), '1 [1]', 'my $n=0; my @v=5,6; my $s=sub ($x) { $n++; @v }; $s(1) [R-]= 3; say $n, " ", @v.raku';
}

{
    @out = ();
    my $n=0; my @v=5,6; my $s=sub ($x) { $n++; @v }; $s(1) X+= 1; out $n, " ", @v.raku;
    is @out.join('~'), '1 [6, 7]', 'my $n=0; my @v=5,6; my $s=sub ($x) { $n++; @v }; $s(1) X+= 1; say $n, " ", @v.raku';
}

{
    @out = ();
    my $n=0; my @v=5,6; my $s=sub ($x) { $n++; @v }; $s(1) Z+= 1,2; out $n, " ", @v.raku;
    is @out.join('~'), '1 [6, 8]', 'my $n=0; my @v=5,6; my $s=sub ($x) { $n++; @v }; $s(1) Z+= 1,2; say $n, " ", @v.raku';
}

{
    @out = ();
    my $n=0; my @v=5,6; my $s=sub ($x) { $n++; @v }; $s(1) X= 7; out $n, " ", @v.raku;
    is @out.join('~'), '1 [7, 7]', 'my $n=0; my @v=5,6; my $s=sub ($x) { $n++; @v }; $s(1) X= 7; say $n, " ", @v.raku';
}

{
    @out = ();
    my $n=0; my @v=5,6; my $s=sub ($x) { $n++; @v }; $s(1) Z= 1,2; out $n, " ", @v.raku;
    is @out.join('~'), '1 [1, 2]', 'my $n=0; my @v=5,6; my $s=sub ($x) { $n++; @v }; $s(1) Z= 1,2; say $n, " ", @v.raku';
}

{
    @out = ();
    my $n=0; my @v=5,6; my $s=sub ($x) { $n++; @v }; $s(1) [X+]= 1; out $n, " ", @v.raku;
    is @out.join('~'), '1 [6, 7]', 'my $n=0; my @v=5,6; my $s=sub ($x) { $n++; @v }; $s(1) [X+]= 1; say $n, " ", @v.raku';
}

{
    @out = ();
    my $n=0; my @v=5,6; my $s=sub ($x) { $n++; @v }; $s(1) [Z+]= 1,2; out $n, " ", @v.raku;
    is @out.join('~'), '1 [6, 8]', 'my $n=0; my @v=5,6; my $s=sub ($x) { $n++; @v }; $s(1) [Z+]= 1,2; say $n, " ", @v.raku';
}

{
    @out = ();
    my $n=0; my @v=5,6; my $s=sub ($x) { $n++; @v }; $s(1) »+=» 1; out $n, " ", @v.raku;
    is @out.join('~'), '1 [6, 7]', 'my $n=0; my @v=5,6; my $s=sub ($x) { $n++; @v }; $s(1) »+=» 1; say $n, " ", @v.raku';
}

{
    @out = ();
    my $n=0; my @v=5,6; sub f($x) { $n++; @v }; f(1) [R-]= 3; out $n, " ", @v.raku;
    is @out.join('~'), '1 [1]', 'my $n=0; my @v=5,6; sub f($x) { $n++; @v }; f(1) [R-]= 3; say $n, " ", @v.raku';
}

{
    @out = ();
    my $n=0; my @v=5,6; sub f($x) { $n++; @v }; f(1) X+= 1; out $n, " ", @v.raku;
    is @out.join('~'), '1 [6, 7]', 'my $n=0; my @v=5,6; sub f($x) { $n++; @v }; f(1) X+= 1; say $n, " ", @v.raku';
}

{
    @out = ();
    my $n=0; my @v=5,6; sub f($x) { $n++; @v }; f(1) Z+= 1,2; out $n, " ", @v.raku;
    is @out.join('~'), '1 [6, 8]', 'my $n=0; my @v=5,6; sub f($x) { $n++; @v }; f(1) Z+= 1,2; say $n, " ", @v.raku';
}

{
    @out = ();
    my $n=0; my @v=5,6; sub f($x) { $n++; @v }; f(1) X= 7; out $n, " ", @v.raku;
    is @out.join('~'), '1 [7, 7]', 'my $n=0; my @v=5,6; sub f($x) { $n++; @v }; f(1) X= 7; say $n, " ", @v.raku';
}

{
    @out = ();
    my $n=0; my @v=5,6; sub f($x) { $n++; @v }; f(1) Z= 1,2; out $n, " ", @v.raku;
    is @out.join('~'), '1 [1, 2]', 'my $n=0; my @v=5,6; sub f($x) { $n++; @v }; f(1) Z= 1,2; say $n, " ", @v.raku';
}

{
    @out = ();
    my $n=0; my @v=5,6; sub f($x) { $n++; @v }; f(1) [X+]= 1; out $n, " ", @v.raku;
    is @out.join('~'), '1 [6, 7]', 'my $n=0; my @v=5,6; sub f($x) { $n++; @v }; f(1) [X+]= 1; say $n, " ", @v.raku';
}

{
    @out = ();
    my $n=0; my @v=5,6; sub f($x) { $n++; @v }; f(1) [Z+]= 1,2; out $n, " ", @v.raku;
    is @out.join('~'), '1 [6, 8]', 'my $n=0; my @v=5,6; sub f($x) { $n++; @v }; f(1) [Z+]= 1,2; say $n, " ", @v.raku';
}

{
    @out = ();
    my $n=0; my @v=5,6; sub f($x) { $n++; @v }; f(1) »+=» 1; out $n, " ", @v.raku;
    is @out.join('~'), '1 [6, 7]', 'my $n=0; my @v=5,6; sub f($x) { $n++; @v }; f(1) »+=» 1; say $n, " ", @v.raku';
}

{
    @out = ();
    my $n=0; my @v=5,6; my class C { method m($x) { $n++; @v } }; my $o=C.new; $o.m(1) [R-]= 3; out $n, " ", @v.raku;
    is @out.join('~'), '1 [1]', 'my $n=0; my @v=5,6; my class C { method m($x) { $n++; @v } }; my $o=C.new; $o.m(1) [R-]= 3; say $n, ';
}

{
    @out = ();
    my $n=0; my @v=5,6; my class C { method m($x) { $n++; @v } }; my $o=C.new; $o.m(1) X+= 1; out $n, " ", @v.raku;
    is @out.join('~'), '1 [6, 7]', 'my $n=0; my @v=5,6; my class C { method m($x) { $n++; @v } }; my $o=C.new; $o.m(1) X+= 1; say $n, " ';
}

{
    @out = ();
    my $n=0; my @v=5,6; my class C { method m($x) { $n++; @v } }; my $o=C.new; $o.m(1) Z+= 1,2; out $n, " ", @v.raku;
    is @out.join('~'), '1 [6, 8]', 'my $n=0; my @v=5,6; my class C { method m($x) { $n++; @v } }; my $o=C.new; $o.m(1) Z+= 1,2; say $n, ';
}

{
    @out = ();
    my $n=0; my @v=5,6; my class C { method m($x) { $n++; @v } }; my $o=C.new; $o.m(1) X= 7; out $n, " ", @v.raku;
    is @out.join('~'), '1 [7, 7]', 'my $n=0; my @v=5,6; my class C { method m($x) { $n++; @v } }; my $o=C.new; $o.m(1) X= 7; say $n, " "';
}

{
    @out = ();
    my $n=0; my @v=5,6; my class C { method m($x) { $n++; @v } }; my $o=C.new; $o.m(1) Z= 1,2; out $n, " ", @v.raku;
    is @out.join('~'), '1 [1, 2]', 'my $n=0; my @v=5,6; my class C { method m($x) { $n++; @v } }; my $o=C.new; $o.m(1) Z= 1,2; say $n, "';
}

{
    @out = ();
    my $n=0; my @v=5,6; my class C { method m($x) { $n++; @v } }; my $o=C.new; $o.m(1) [X+]= 1; out $n, " ", @v.raku;
    is @out.join('~'), '1 [6, 7]', 'my $n=0; my @v=5,6; my class C { method m($x) { $n++; @v } }; my $o=C.new; $o.m(1) [X+]= 1; say $n, ';
}

{
    @out = ();
    my $n=0; my @v=5,6; my class C { method m($x) { $n++; @v } }; my $o=C.new; $o.m(1) [Z+]= 1,2; out $n, " ", @v.raku;
    is @out.join('~'), '1 [6, 8]', 'my $n=0; my @v=5,6; my class C { method m($x) { $n++; @v } }; my $o=C.new; $o.m(1) [Z+]= 1,2; say $n';
}

{
    @out = ();
    my $n=0; my @v=5,6; my class C { method m($x) { $n++; @v } }; my $o=C.new; $o.m(1) »+=» 1; out $n, " ", @v.raku;
    is @out.join('~'), '1 [6, 7]', 'my $n=0; my @v=5,6; my class C { method m($x) { $n++; @v } }; my $o=C.new; $o.m(1) »+=» 1; say $n, "';
}

{
    @out = ();
    my class C { has @.a is rw = 5,6; }; my $n=0; my @v; my $o=C.new; $o.a [R-]= 3; out $n, " ", @v.raku, $o.a.raku;
    is @out.join('~'), '0 [][1]', 'my class C { has @.a is rw = 5,6; }; my $n=0; my @v; my $o=C.new; $o.a [R-]= 3; say $n, " ", @v.raku';
}

{
    @out = ();
    my class C { has @.a is rw = 5,6; }; my $n=0; my @v; my $o=C.new; $o.a X+= 1; out $n, " ", @v.raku, $o.a.raku;
    is @out.join('~'), '0 [][6, 7]', 'my class C { has @.a is rw = 5,6; }; my $n=0; my @v; my $o=C.new; $o.a X+= 1; say $n, " ", @v.raku, ';
}

{
    @out = ();
    my class C { has @.a is rw = 5,6; }; my $n=0; my @v; my $o=C.new; $o.a Z+= 1,2; out $n, " ", @v.raku, $o.a.raku;
    is @out.join('~'), '0 [][6, 8]', 'my class C { has @.a is rw = 5,6; }; my $n=0; my @v; my $o=C.new; $o.a Z+= 1,2; say $n, " ", @v.raku';
}

{
    @out = ();
    my class C { has @.a is rw = 5,6; }; my $n=0; my @v; my $o=C.new; $o.a X= 7; out $n, " ", @v.raku, $o.a.raku;
    is @out.join('~'), '0 [][7, 7]', 'my class C { has @.a is rw = 5,6; }; my $n=0; my @v; my $o=C.new; $o.a X= 7; say $n, " ", @v.raku, $';
}

{
    @out = ();
    my class C { has @.a is rw = 5,6; }; my $n=0; my @v; my $o=C.new; $o.a Z= 1,2; out $n, " ", @v.raku, $o.a.raku;
    is @out.join('~'), '0 [][1, 2]', 'my class C { has @.a is rw = 5,6; }; my $n=0; my @v; my $o=C.new; $o.a Z= 1,2; say $n, " ", @v.raku,';
}

{
    @out = ();
    my class C { has @.a is rw = 5,6; }; my $n=0; my @v; my $o=C.new; $o.a [X+]= 1; out $n, " ", @v.raku, $o.a.raku;
    is @out.join('~'), '0 [][6, 7]', 'my class C { has @.a is rw = 5,6; }; my $n=0; my @v; my $o=C.new; $o.a [X+]= 1; say $n, " ", @v.raku';
}

{
    @out = ();
    my class C { has @.a is rw = 5,6; }; my $n=0; my @v; my $o=C.new; $o.a [Z+]= 1,2; out $n, " ", @v.raku, $o.a.raku;
    is @out.join('~'), '0 [][6, 8]', 'my class C { has @.a is rw = 5,6; }; my $n=0; my @v; my $o=C.new; $o.a [Z+]= 1,2; say $n, " ", @v.ra';
}

{
    @out = ();
    my class C { has @.a is rw = 5,6; }; my $n=0; my @v; my $o=C.new; $o.a »+=» 1; out $n, " ", @v.raku, $o.a.raku;
    is @out.join('~'), '0 [][6, 7]', 'my class C { has @.a is rw = 5,6; }; my $n=0; my @v; my $o=C.new; $o.a »+=» 1; say $n, " ", @v.raku,';
}
