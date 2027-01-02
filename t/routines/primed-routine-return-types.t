use Test;

# What a routine that `.assuming` made returns is checked against the return
# type of its routine, also when every argument was assumed. The primed routine
# itself declares no return type.

plan 27;

sub raku($a --> Int) { $a.raku }
sub older($a) returns Int { $a.raku }
sub explicit($a --> Int) { my $z = 1; return $a.raku }
sub two($a, $b --> Int) { $a.raku }
sub clause($a, $b where True --> Int) { $a.raku }
sub defined($a --> Int:D) { Int }
sub fine($a, $b --> Int) { $a + $b }
sub coerced($a --> Int()) { ~$a }
my &anon = sub ($a --> Int) { $a.raku };
class C { method m($a --> Int) { $a.raku } }

sub wrong(&c, $what) { throws-like { c() }, X::TypeCheck::Return, $what }

wrong &raku.assuming(5), 'an Int assumed';
wrong &raku.assuming("x"), 'a Str assumed';
wrong &raku.assuming((a => 1)), 'a Pair assumed';
wrong &raku.assuming([1, 2]), 'an Array assumed';
wrong &older.assuming(5), 'a type written with `returns`';
wrong &explicit.assuming(5), 'an explicit return';
wrong &anon.assuming(5), 'an anonymous sub';
wrong &two.assuming(5, 6), 'both of two arguments assumed';
wrong &defined.assuming(5), 'a type object for `Int:D`';
wrong C.^find_method('m').assuming(C, 1), 'a method';
{
    my &g = &two.assuming(5);
    throws-like { g(3) }, X::TypeCheck::Return, 'one of two assumed';
    my &h := &clause.assuming((a => 1));
    throws-like { h(4) }, X::TypeCheck::Return, 'a Pair before a `where`';
    my &i = &raku.assuming(*);
    throws-like { i(5) }, X::TypeCheck::Return, 'a `*` filled by the call';
}

is &fine.assuming(1, 2)(), 3, 'a right value, all assumed';
is &fine.assuming(1)(2), 3, 'a right value, one assumed';
my $n = &coerced.assuming("42")();
is $n.^name, 'Int', 'a coercion return type';
is $n, 42, '... and its value';
{
    my &f = &raku.assuming(5);
    my $died = 0;
    for ^300 { try { f(); CATCH { default { $died++ } } } }
    is $died, 300, 'checked on every call';
}

my &p = &fine.assuming(1);
is &p.returns.raku, 'Mu', '.returns of a primed routine';
is &p.of.raku, 'Mu', '.of';
is &p.signature.raku, ':($b)', '.signature';
nok &p ~~ Callable[Int], 'it is no Callable[Int]';
ok &fine ~~ Callable[Int], '... though its routine is';
dies-ok { my Int &y = &p }, 'nor can it go into a typed `&` variable';

{
    my $f = -> $a --> Int { $a };
    my $g = $f.assuming();
    is $g.returns.raku, 'Mu', '.returns of a block primed with nothing';
    nok $g ~~ Callable[Int], '... which is no Callable[Int] either';
    is $g(3), 3, '... and still runs';
}
