use Test;

# An anonymous `sub` called through the variable that holds it: its frame is a
# routine's, so `return` and `fail` end it, and `$_`, `$/` and `$!` are its own.

plan 44;

sub twice(&f, |c) { my $r; $r = f(|c) for ^3; $r }

{
    my &add = sub ($a, $b) { return $a + $b };
    my $r;
    $r = add(1, 2) for ^3;
    is $r, 3, 'return of an expression';
    my &last = sub ($a) { $a * 2 };
    $r = last(4) for ^3;
    is $r, 8, 'the last statement is the value';
    my &early = sub ($a) { if $a > 0 { return 'pos' }; if $a < 0 { return 'neg' }; 'zero' };
    is (1, -1, 0, 5).map({ early($_) }).join(','), 'pos,neg,zero,pos', 'an early return';
    my &none = sub () { return };
    $r = 5;
    $r = none() for ^3;
    ok $r === Any || $r === Nil, 'a bare return';
    my &const = sub { 42 };
    $r = const() for ^3;
    is $r, 42, 'no signature';
    my &ret-list = sub ($a) { return $a, $a + 1 };
    $r = ret-list(1) for ^3;
    is-deeply $r, (1, 2), 'return of a list';
}

{
    my &loopy = sub ($n) { for 1 .. 10 { return $_ if $_ * $_ > $n }; -1 };
    is (3, 10, 1000).map({ loopy($_) }).join(','), '2,4,-1', 'a return out of a loop';
    my &nested = sub ($n) { my $s = 0; while True { $s++; return $s if $s >= $n } };
    is (1, 4).map({ nested($_) }).join(','), '1,4', 'a return out of a while';
}

{
    my $count = 0;
    my &bump = sub ($by) { $count += $by; return $count };
    bump(2) for ^3;
    is $count, 6, 'a captured variable is written';
    is bump(1), 7, 'and returned';
    my @seen;
    my &note = sub ($x) { @seen.push($x); return @seen.elems };
    note($_) for <a b c>;
    is-deeply @seen, ['a', 'b', 'c'], 'a captured array is pushed to';
    my &own = sub ($x) { my $y = $x + 1; my @l = $x, $y; return @l.sum };
    is (1, 2, 3).map({ own($_) }).join(','), '3,5,7', 'variables of its own';
}

{
    my &inner = sub ($x) { return $x + 1 };
    my &outer = sub ($x) { my $r = inner($x); return $r * 10 };
    is (1, 2, 3).map({ outer($_) }).join(','), '20,30,40',
        'the return of a sub it calls ends that one only';
    my &fact = sub ($n) { return $n < 2 ?? 1 !! $n * fact($n - 1) };
    is fact(6), 720, 'recursion through the variable';
}

sub outer-routine($n) {
    my &f = sub ($x) { return $x * 2 };
    my $r = 0;
    $r += f($_) for 1 .. $n;
    return "done $r";
}
is outer-routine(3), 'done 12', 'the return does not end the enclosing sub';

sub block-in-sub() {
    my &b = -> $x { return $x };
    my &s = sub (&c) { c(7); return 'not reached' };
    s(&b);
    'after';
}
is block-in-sub(), 7, 'a block returns from the sub it was written in, through an anonymous one';

{
    my &bad = sub ($x) { fail "no $x" if $x > 1; return $x };
    my $r;
    $r = bad(1) for ^3;
    is $r, 1, 'no failure';
    $r = bad(2);
    isa-ok $r, Failure, 'fail gives a Failure';
    is $r.exception.message, 'no 2', 'with its message';
    $r.so;
    my &dies = sub ($x) { die "bad $x" if $x > 1; return $x };
    dies(1) for ^3;
    throws-like { dies(2) }, X::AdHoc, message => 'bad 2', 'die goes on to the caller';
    is dies(1), 1, 'the frame is closed after a die';
}

{
    my &typed = sub (Int $x) { return $x + 1 };
    typed(1) for ^3;
    throws-like { typed('a') }, X::TypeCheck::Binding::Parameter, 'a parameter type is checked';
    my &plain = sub ($x) { return $x };
    plain(1) for ^3;
    is plain(1 | 2).^name, 'Junction', 'a junction is threaded over the call';
    dies-ok { plain() }, 'too few arguments';
    dies-ok { plain(1, 2) }, 'too many arguments';
    dies-ok { plain(Mu) }, 'an undeclared type is Any';
    my &r-int = sub ($x --> Int) { return $x };
    r-int(1) for ^3;
    is r-int(3), 3, 'a return type is met';
    throws-like { r-int('a') }, X::TypeCheck::Return, 'and checked';
    my &r-fail = sub ($x --> Int) { fail 'f' if $x == 2; return $x };
    r-fail(1) for ^3;
    isa-ok r-fail(2), Failure, 'a Failure passes the return type';
    my &ro = sub ($x) { $x = 5; return $x };
    dies-ok { ro(1) }, 'a parameter is readonly';
}

{
    sub topic-of-caller() { CALLER::<$_> }
    my &asks = sub ($x) { return topic-of-caller() };
    my $r = 'unset';
    for <a b c> { $r = asks(1) }
    nok $r.defined, 'its $_ is its own, not that of the loop calling it';
    my &matches = sub ($s, $re) { return so $s ~~ $re };
    'keep' ~~ /k(.)ep/;
    my $m;
    $m = matches('xyz', /y/) for ^3;
    ok $m, 'a match inside';
    is ~$/, 'keep', 'leaves the $/ of the caller';
    is ~$0, 'e', 'and its captures';
}

{
    my &me = sub ($n) { return $n < 1 ?? 'end' !! &?ROUTINE($n - 1) };
    is (^3).map({ me($_) }).join(','), 'end,end,end', '&?ROUTINE is the sub';
    my &trace = sub ($x) { die 'here' if $x; return 1 };
    trace(0) for ^3;
    try { trace(1) }
    is $!.backtrace.list.grep(!*.is-setting).head(1)>>.line.join, $?LINE - 3, 'the backtrace starts in the sub';
}

{
    class Holder {
        has $.k = 3;
        has &.op;
        method run($n) { my &f = sub ($x) { return $x * self.k }; my $r = 0; $r += f($_) for 1 .. $n; $r }
        method via($n) { my $r = 0; $r += &!op($_) for 1 .. $n; $r }
    }
    is Holder.new.run(4), 30, 'self of the enclosing method';
    is Holder.new(op => sub ($x) { return $x + 1 }).via(3), 9, 'a sub in an attribute';
}

is twice(sub ($a, $b) { return $a ~ $b }, 'x', 'y'), 'xy', 'called through a &f parameter';

{
    my @subs = (1 .. 3).map(-> $n { sub ($x) { return $x + $n } });
    is @subs.map({ $_(10) }).join(','), '11,12,13', 'each sub has its own capture';
    is-deeply [3, 1, 2].sort(sub ($a, $b) { return $a <=> $b }).List, (1, 2, 3), 'a comparator';
    my &opt = sub ($x, $y = 5) { return $x + $y };
    is (opt(1), opt(1, 2), opt(3)).join(','), '6,3,8', 'an omitted parameter';
    my &named = sub ($x, :$y = 1) { return $x * $y };
    is (named(2), named(2, y => 3), named(4)).join(','), '2,6,4', 'a named parameter';
    my &arr = sub (@l) { return @l.elems };
    is (arr([1, 2]), arr((1, 2, 3)), arr([])).join(','), '2,3,0', 'an array parameter';
}
