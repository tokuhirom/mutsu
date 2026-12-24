use Test;

# Stores through what a call, an accessor or a Proxy handed back, and operands a
# later one writes (#23611).

plan 31;

# --- a method that is not rw runs, and its value is refused by name
{
    my $runs = 0;
    class Plain {
        method three { $runs++; 3 }
        method list  { $runs++; my @a = 1, 2 }
        method nil   { Nil }
        method with($n) { $n }
    }
    throws-like { Plain.new.three = 4 }, X::Assignment::RO,
        message => 'Cannot modify an immutable Int (3)', 'a value a method returned';
    is $runs, 1, '... which ran';
    lives-ok { Plain.new.list = 4 }, 'an array it returned takes the store';
    throws-like { Plain.new.nil = 4 }, X::Assignment::RO,
        message => 'Cannot modify an immutable Nil value', 'Nil';
    dies-ok { Plain.new.with(7) = 4 }, 'a parameter it returned';
    throws-like { Plain.new.three += 4 }, X::Assignment::RO,
        message => 'Cannot modify an immutable Int (3)', '+= on one';
}

# --- .?
{
    my $o = 5;
    throws-like { $o.?nope = 3 }, X::Assignment::RO,
        message => 'Cannot modify an immutable Nil value', '.? of a missing method';
    throws-like { $o.?nope += 3 }, X::Assignment::RO,
        message => 'Cannot modify an immutable Nil value', '... with +=';
    class Rw { has $.a is rw = 1 }
    my $rw = Rw.new;
    $rw.?a = 3;
    is $rw.a, 3, '.? of an rw accessor';
    $rw.?a += 3;
    is $rw.a, 6, '... with +=';
}

# --- a declaration as the argument
{
    my $pair = Pair.new('a', my $v = 3);
    $pair.value += 2;
    is $v, 5, 'Pair.new holds a variable declared in its argument';
    my $c = \(my $w = 4);
    $c[0] = 5;
    is $w, 5, 'and so does a capture';
}

# --- the container an assignment through a call yields
{
    my $z = 1;
    sub l() is rw { $z }
    my $r := (l() += 3);
    $r = 9;
    is $z, 9, 'bound';
    (l() += 3) = 20;
    is $z, 20, 'assigned to';
}

# --- a Proxy that holds nothing yet
{
    my $x;
    my $p := Proxy.new(FETCH => method { $x }, STORE => method ($v) { $x = $v });
    $p.push(3);
    is-deeply $x, [3], 'push makes the Array';
    $x = Any;
    $p.append(1, 2);
    is-deeply $x, [1, 2], 'append';
    $p.push(3);
    is-deeply $x, [1, 2, 3], 'the next push goes to the same one';
    $x = Any;
    $p[1].push(3);
    is $x.raku, '$[Any, [3]]', 'push on an element';
}

# --- .AT-KEY and .AT-POS
{
    my %h;
    %h.AT-KEY('a')++;
    is-deeply %h, { a => 1 }, '++ on a missing entry';
    class H is Hash { }
    my $h = H.new;
    $h.AT-KEY('a')++;
    is $h<a>, 1, '... of a class that is Hash';
    $h.AT-KEY('a') += 2;
    is $h<a>, 3, '+=';
    $h.AT-KEY('b') = 5;
    is $h<b>, 5, '=';
    class A is Array { }
    my $a = A.new;
    $a.AT-POS(0)++;
    is $a[0], 1, '++ on an element of a class that is Array';
}

# --- $x [&op]= v
{
    my $t = 'a';
    $t [&infix:<~>]= 'k';
    is $t, 'ak', 'an operator named in full';
    is ($t [&infix:<~>]= 'z'), 'akz', '... in an expression';
    my &f = * ~ '-' ~ *;
    $t [&(&f)]= 'e';
    is $t, 'akz-e', 'a contextualized callable';
}

# --- operands that a later one writes
{
    my @a = 1;
    @a[0] += do { @a[0] = 20; 1 };
    is @a[0], 21, 'an array element';
    my %h = a => 1;
    %h<a> += do { %h<a> = 20; 1 };
    is %h<a>, 21, 'a hash element';
    my $x = 1;
    my $y := $x;
    $y += do { $x = 20; 1 };
    is $x, 21, 'the variable the left side is bound to';
    $x = 1;
    is $y + do { $x = 20; 1 }, 21, '... read only';
    $x = 1;
    is $x + do { $y = 30; 1 }, 31, '... and the other way round';
}
