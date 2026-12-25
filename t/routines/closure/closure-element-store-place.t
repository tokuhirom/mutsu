use Test;

plan 46;

# Which container a closure's element store writes, when more than one place
# knows a variable of that name.

# a package block's variable
package P1 {
    my @a = 1, 2;
    my %h = a => 1;
    our &set = -> $v { @a[0] = $v; %h<a> = $v };
    our sub seen { "@a[0] %h<a>" }
    our sub direct($v) { @a[1] = $v }
}
P1::set(5); P1::set(6);
is P1::seen(), '6 6', "a package block's variables";
P1::direct(3);
is P1::seen(), '6 6', '... after a store by a routine';

# an `our` container
our @o = 1, 2;
my &so = -> $v { @o[0] = $v };
so(7); so(8);
is @o[0], 8, 'an our array';
is @OUR::o[0], 8, '... in the package';
our %oh;
my &soh = -> $k { %oh{$k} = 1 };
soh('a'); soh('b');
is %oh.keys.sort.join, 'ab', 'an our hash';

# a class body's variable
class C {
    my @log;
    my &note-it = -> $v { @log[+@log] = $v };
    method add($v) { note-it($v); self }
    method log { @log.join(',') }
}
is C.new.add(1).add(2).log, '1,2', "a class body's array";

# replaced and rebound
my @r = 1, 2;
my &sr = -> $v { @r[0] = $v };
sr(3);
@r := [10, 20, 30];
sr(4);
is @r.join(','), '4,20,30', 'an array bound to another one';
@r = 5, 6;
sr(1);
is @r.join(','), '1,6', '... and assigned';

# elements that are containers of their own
my $x = 1;
my @b = 0, 0;
@b[0] := $x;
my &sb = -> $v { @b[0] = $v };
sb(9);
is $x, 9, 'an element bound to a variable';
my %hb;
%hb<k> := $x;
my &shb = -> $v { %hb<k> = $v };
shb(11);
is $x, 11, 'a hash value bound to a variable';

# what is stored
my @v;
my &sv = -> $i, \v { @v[$i] = v };
my @inner = 1, 2;
sv(0, @inner);
@inner[0] = 5;
is @v[0][0], 5, 'an array is stored itself';
is @v.elems, 1, '... as one item';
sv(1, Nil);
ok @v[1] === Any, 'Nil stores the default';
sv(2, (1, 2));
is @v[2].elems, 2, 'a list is one item';
my $y = 1;
sv(3, $y);
$y = 2;
is @v[3], 1, 'a variable is copied';

# what the index is
my @i = 1, 2, 3;
my &si = -> $k, $v { @i[$k] = $v };
si('1', 5);
is @i[1], 5, 'a string index';
si(1.7, 6);
is @i[1], 6, 'a fractional index';
dies-ok { si(-1, 0) }, 'a negative index dies';
si(*-1, 9);
is @i[2], 9, 'an index from the end';
my %k;
my &sk = -> $k, $v { %k{$k} = $v };
sk(1, 'a'); sk(1.5, 'b'); sk(True, 'c');
is %k.keys.sort.join(' '), '1 1.5 True', 'hash keys are strings';

# typed containers
my %t{Int};
my &st = -> $k { %t{$k} = 1 };
st(1); st(2);
ok %t.keys.all ~~ Int, 'a hash with typed keys';
dies-ok { st('x') }, '... checks them';
my Str %sv;
my &ssv = -> $v { %sv<a> = $v };
ssv('x');
dies-ok { ssv(1) }, 'a typed hash checks the value';
is %sv<a>, 'x', '... and keeps the old one';
my int @n = 1, 2;
my &sn = -> $v { @n[0] = $v };
sn(5);
is @n[0], 5, 'a native array';
constant @c = 1, 2;
my &sc = -> $v { @c[0] = $v };
dies-ok { sc(1) }, 'a constant list dies';

# a routine's parameter
sub param(@p) { my &f = -> $v { @p[0] = $v }; f(3); f(4); @p[0] }
my @arg = 1, 2;
is param(@arg), 4, "a parameter's array";
is @arg[0], 4, "... is the caller's";

# the same body called from a place with a variable of that name
sub maker { my @z = 0, 0; (-> $v { @z[0] = $v }, { @z.join(',') }) }
my (&put-z, &show-z) := maker();
{ my @z = 7, 7; put-z(1); put-z(2); is @z.join(','), '7,7', 'not the caller\'s array' }
is show-z(), '2,0', '... but its own';

# threads
my @s = 0 xx 8;
my %sh;
my $lock = Lock.new;
my &fill = -> $i { @s[$i] = $i };
await (^8).map: -> $i { start { fill($i); $lock.protect({ %sh{$i} = 1 }) } };
is @s.join(','), '0,1,2,3,4,5,6,7', 'stores from threads';
is %sh.elems, 8, '... into a hash';

# a step
our %oc;
my &co = -> $k { %oc{$k}++ };
co('a'); co('a');
is %oc<a>, 2, 'an increment in an our hash';
my %c = n => 1.5, s => 'az', b => True, big => 2**64;
my &inc = -> $k { ++%c{$k} };
is inc('n'), 2.5, 'of a Rat';
is inc('s'), 'ba', '... a string';
is inc('big'), 2**64 + 1, '... a big number';
is inc(1) + inc(1), 3, '... at a number';
my $cv = 5;
%c<v> := $cv;
inc('v');
is $cv, 6, '... of a bound variable';
my Int %ti;
my &ti = -> $k { %ti{$k}-- };
ti('a'); ti('a');
is %ti<a>, -2, '... in a typed hash';
my %cs;
my &count-up = -> $k { $lock.protect({ %cs{$k}++ }) };
await (^4).map: { start { count-up('x') for ^50 } };
is %cs<x>, 200, '... from threads';

# an element that has been handed out as a container
my @e = 1, 2;
my &se = -> $i, $v { @e[$i] = $v };
my $held := se(0, 5);
se(0, 6);
is $held, 6, 'a store through the container handed out before';
$held = 7;
is @e[0], 7, '... and the other way round';
my Int $typed = 1;
@e[1] := $typed;
dies-ok { se(1, 'x') }, 'an element bound to a typed variable checks';
se(1, 3);
is $typed, 3, '... and stores';
@e[1] := 42;
dies-ok { se(1, 4) }, 'an element bound to a value dies';
$_++ for @e[0];
se(0, 'a');
is @e[0] ~ $held, 'aa', 'a value of another type';
