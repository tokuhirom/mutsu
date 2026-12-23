use Test;

# A `*%o` holds the container of each variable passed by name, also when the
# light call path fills it (#22600). Every call runs a few times, so that its
# call site is warm.

plan 16;

sub st(*%o)   { %o<x> = 7; %o<x> }
sub rd(*%o)   { %o<x> }
sub keep(*%o) { my $k := %o<x>; -> { $k = 11 } }
sub warm(&c)  { (^4).map({ c() }).unique(:with(&[eqv])).map(*.gist).join('|') }

is warm({ my $v = 1; st(x => $v); $v }), '7', 'a lexical';
is warm({ my $x = 1; st(:$x); $x }), '7', 'the :$x form';
is warm({ sub g($p is copy) { st(x => $p); $p }; g(1) }), '7', 'an `is copy` parameter';
is warm({ sub g($p is rw) { st(x => $p) }; my $v = 1; g($v); $v }), '7', 'an `is rw` parameter';
is warm({ sub g($p) { try st(x => $p); $p }; g(1) }), '1', 'a read-only parameter keeps its value';
is warm({ my $v = 1; my &f = { st(x => $v) }; f(); $v }), '7', 'a variable of an outer scope';
is warm({ my @a = 1, 2; for @a { st(x => $_) }; @a.join('/') }), '7/7', 'the topic over an array';
is warm({ my @a = 1, 2; st(x => @a[0]); @a.join('/') }), '7/2', 'an array element';
is warm({ my %h = a => 1; st(x => %h<a>); %h<a> }), '7', 'a hash element';
is warm({ my @a = 1, 2; sub ps(*%o) { %o<x>.push(3) }; ps(x => @a); @a.join('/') }), '1/2/3', 'an array';
is warm({ my $v = 1; sub two(*%o) { %o<x> = 2; %o<y> }; two(x => $v, y => $v) }), '2', 'one variable passed twice';
is warm({ my $v = 1; rd(x => $v, y => $v++) }), '2', 'a later argument that changes it';
is warm({ my Int $v = 1; sub bad(*%o) { %o<x> = 'a' }; (try { bad(x => $v); 'ok' }) // 'type' }), 'type',
    'its type still applies';
is warm({ sub r($n, *%o) { $n ?? r($n - 1, x => %o<x>) !! (%o<x> = 3) }; my $v = 1; r(3, x => $v); $v }), '3',
    'through a recursion';

{
    # The caller goes on using a variable it has passed.
    my $sum = 0;
    for ^20 -> $i { my $v = $i; rd(x => $v); $v += 1; $sum += $v }
    is $sum, 210, 'the variable is an ordinary one after the call';
}
{
    my @seen;
    for 1..3 { my $v = $_; my $c = -> { $v }; rd(x => $v); @seen.push($c); $v *= 10 }
    is @seen.map({ $_() }).join(' '), '10 20 30', 'each iteration has a variable of its own';
}
