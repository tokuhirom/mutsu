use Test;

# The levels that a write through a binding, a parameter or a topic creates
# below a typed Hash or Array obey its element type, as those of a direct
# store do (#25468).

plan 38;

sub refuses(&write, $message, $name) {
    my $said = '';
    { write(); CATCH { default { $said = .message } } }
    ok $said.starts-with($message), $name or diag $said;
}
sub set-rw($x is rw) { $x = 3 }
class Setter { method set($x is rw) { $x = 3 } }

{
    my Int %h;
    my $wanted = "Type check failed for an element of \%h\{'a'}; expected Int but got Hash (\{})";
    refuses { my $x := %h<a><b>; $x = 3 }, $wanted, 'a bound element';
    refuses { my $x := %h<a><b><c>; $x = 3 }, $wanted, 'three levels';
    refuses { set-rw(%h<a><b>) }, $wanted, 'a parameter of a sub';
    refuses { Setter.set(%h<a><b>) }, $wanted, 'a parameter of a method';
    refuses { given %h<a><b> { $_ = 3 } }, $wanted, 'a topic';
    refuses { for %h<a><b>, 1 { $_ = 3 } }, $wanted, 'a loop topic';
    refuses { my $x := %h<a><b>; $x++ }, $wanted, 'an increment';
    refuses { my $x := %h<a><b>; $x ~= 'x' }, $wanted, 'a compound assignment';
    refuses { my $x := %h<a>[0]; $x = 3 },
        "Type check failed for an element of \%h\{'a'}; expected Int but got Array ([])",
        'an Array is no Int either';
    refuses { my $x := %h<a>; $x.push(3) },
        "Type check failed for an element of \%h\{'a'}; expected Int but got Array ([])",
        'a push on a bound element';
    is %h.elems, 0, 'nothing was stored';
}
{
    my Int @a;
    refuses { my $x := @a[0][1]; $x = 3 },
        'Type check failed for an element of @a[0]; expected Int but got Array ([])',
        'an element of an Array';
    refuses { my $x := @a[0]; $x.push(3) },
        'Type check failed for an element of @a[0]; expected Int but got Array ([])',
        'a push on it';
    is @a.elems, 0, 'nothing was stored';
}
{
    my Int %h{Int};
    refuses { my $x := %h{1}<b>; $x = 3 },
        'Type check failed in assignment to element of %h; expected Int but got Hash ({})',
        'a hash with object keys';
    refuses { %h{1}<b> = 3 },
        'Type check failed in assignment to element of %h; expected Int but got Hash ({})',
        'and its direct store';
}
{
    my Array[Int] %h;
    my $x := %h<a>[1];
    $x = 3;
    isa-ok %h<a>, Array[Int], 'the created level has the element type';
    is %h<a>[1], 3, 'and holds the value';
    dies-ok { %h<a>[0] = 's' }, 'and checks later stores';
    my $y := %h<b>;
    $y.push(4);
    isa-ok %h<b>, Array[Int], 'so does one that a push creates';
    dies-ok { $y.push('s') }, 'which checks later pushes';
}
{
    my Hash[Array[Int]] %h;
    my $x := %h<a><b>[1];
    $x = 4;
    isa-ok %h<a>, Hash[Array[Int]], 'the outer of two typed levels';
    isa-ok %h<a><b>, Array[Int], 'the inner one';
}
{
    my class C is Hash { }
    my C %h;
    %h<a><b> = 3;
    isa-ok %h<a>, C, 'a direct store makes an object of the element class';
    my $x := %h<c><d>;
    $x = 4;
    isa-ok %h<c>, C, 'and one through a binding';
    is %h<c><d>, 4, 'with the value in it';
}
{
    my class Own { method push($x) { "own $x" } }
    my Own %h;
    is %h<a>.push(3), 'own 3', "the element type's own push";
    is %h.elems, 0, 'which stores nothing';
}
{
    my Associative %h;
    refuses { %h<a><b> = 3 }, "Cannot modify an immutable 'Associative' type object",
        'a role makes no container';
    refuses { my $x := %h<a><b>; $x = 3 }, "Cannot modify an immutable 'Associative' type object",
        'nor through a binding';
    my Mu %m;
    refuses { %m<a><b> = 3 }, 'Cannot resolve caller postcircumfix:<{ }>(Mu:U',
        'Mu has no elements';
}
{
    my Hash $s;
    my $x := $s<a><b>;
    $x = 3;
    is-deeply $s, ${ a => { b => 3 } }, 'an element of an undefined Hash variable';
    dies-ok { $s = 5 }, 'which still checks its type';
    is $s<a><b>, 3, 'and keeps its value';
    my Array $t;
    set-rw($t[1]);
    is $t[1], 3, 'an element of an undefined Array variable';
    my Array $u;
    refuses { my $y := $u<a>; $y = 3 },
        'Type check failed in assignment to $u; expected Array but got Hash ({})',
        'the wrong kind of subscript';
    my @seen;
    for ^2 { my Hash $l; my $y := $l<a>; $y = $_; @seen.push($l<a>) }
    is-deeply @seen, [0, 1], 'a variable declared in a loop';
}
{
    my %h;
    { use fatal; Setter.set(%h<a><b>) }
    is %h<a><b>, 3, 'a missing element as a method argument under use fatal';
}
