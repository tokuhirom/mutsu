use Test;

# A store through `substr-rw` obeys the container it writes to, and there is
# no store where there is no container (#24681).

plan 30;

my $refused = "'substr-rw' requires a writeable container";

throws-like { "abcdef".substr-rw(1, 2) = "X" }, X::AdHoc, 'a literal', message => $refused;
throws-like { substr-rw("abcdef", 1, 2) = "X" }, X::AdHoc, 'the sub on a literal', message => $refused;
throws-like { 12345.substr-rw(0, 1) = "2" }, X::AdHoc, 'a number', message => $refused;
{
    my $s = "abc";
    throws-like { $s.uc.substr-rw(1) = "X" }, X::AdHoc, 'what a method returned', message => $refused;
    throws-like { ($s ~ "d").substr-rw(0, 1) = "Z" }, X::AdHoc, 'an expression', message => $refused;
    is $s, "abc", '... and the variable keeps its value';
}
{
    my class C { has $.s = "abc" }
    my $c = C.new;
    throws-like { $c.s.substr-rw(1, 1) = "X" }, X::AdHoc, 'a readonly accessor', message => $refused;
    is $c.s, "abc", '... which keeps the attribute';
}
{
    my @a = 1, 2;
    throws-like { @a.substr-rw(0, 1) = "2" }, X::AdHoc, 'an array', message => $refused;
}

{
    my $x := "abcdef".substr-rw(1, 2);
    isa-ok $x, Failure, 'a window on a literal is a Failure';
    is $x.exception.message, $refused, '... with the same message';
    isa-ok substr-rw("abcdef", 1, 2), Failure, 'and through the sub';
}

{
    my Int $i = 12345;
    throws-like { $i.substr-rw(1, 1) = "9" }, X::TypeCheck::Assignment, 'a typed variable refuses a Str',
        message => 'Type check failed in assignment to $i; expected Int but got Str ("12345")';
    throws-like { substr-rw($i, 1, 1) = "9" }, X::TypeCheck::Assignment, 'and through the sub';
    is-deeply $i, 12345, '... and keeps its value';
    my subset Short of Str where *.chars < 5;
    my Short $s = "abc";
    $s.substr-rw(1, 1) = "XY";
    is $s, "aXYc", 'a value of the type is stored';
    throws-like { $s.substr-rw(1, 1) = "PQR" }, X::TypeCheck::Assignment, 'one that is not is refused';
    is $s, "aXYc", '... and the variable keeps its value';
}
{
    my $i = 12345;
    my $r := $i.substr-rw(1, 1);
    is-deeply $i, "12345", 'a number becomes its text';
    $r = "9";
    is $i, "19345", '... which the window writes into';
}

{
    my $u;
    throws-like { $u.substr-rw(0, 1) = "9" }, X::Method::NotFound, 'Any has no such method',
        message => "No such method 'substr-rw' for invocant of type 'Any'";
    throws-like { substr-rw($u, 0, 1) = "9" }, X::Method::NotFound, 'nor through the sub';
    my Str $s;
    throws-like { $s.substr-rw(0, 1) = "9" }, X::Multi::NoMatch, 'Str:U matches no candidate';
    throws-like { Int.substr-rw(0, 1) }, X::Multi::NoMatch, 'nor does Int:U';
}

{
    my $l = ("abc", "d");
    throws-like { $l[0].substr-rw(1, 1) = "X" }, X::AdHoc, 'an element of a List', message => $refused;
    my %m := Map.new("a", "abc");
    throws-like { %m<a>.substr-rw(1, 1) = "X" }, X::AdHoc, 'a value of a Map', message => $refused;
    my @a = <abc def>;
    @a[0].substr-rw(1, 1) = "X";
    is @a, "aXc def", 'an element of an Array is written';
    my %h = a => { b => "abc" };
    %h<a><b>.substr-rw(1, 1) = "X";
    is %h<a><b>, "aXc", 'and a nested one';
    my Int @i = 123, 4;
    throws-like { @i[0].substr-rw(1, 1) = "9" }, X::TypeCheck::Assignment, 'one of a typed Array refuses a Str';
}
{
    my role Indexed { method AT-POS(\SELF: $i) is raw { SELF.substr-rw($i, 1) } }
    my $x = "asd" but Indexed;
    is $x[0, 1], "a s", 'the AT-POS of a role reads through substr-rw';
}
