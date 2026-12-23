use Test;

# An `@` / `%` attribute is assigned the elements of what fills it: it shares
# no element container with the source, and every element is writable (#23279).

plan 15;

my class P { has %.h is rw; has @.a is rw }
my class B { has %.h; submethod BUILD(:%!h) { } }

{
    sub mk($class, *%h) { $class.new(h => %h) }
    my $p = mk(P, :a(1));
    lives-ok { $p.h<a> = 3 }, 'a slurpy hash given to .new';
    is-deeply $p.h, { a => 3 }, '... is written';
    my $b = mk(B, :a(1));
    lives-ok { $b.h<a> = 3 }, 'a slurpy hash bound by BUILD(:%!h)';
    is-deeply $b.h, { a => 3 }, '... is written';
}
{
    sub mk(*%h) { my $p = P.new; $p.h = %h; $p }
    my $p = mk(:a(1));
    lives-ok { $p.h<a> = 3 }, 'a slurpy hash assigned to an accessor';
    is-deeply $p.h, { a => 3 }, '... is written';
}
{
    sub mk(*%h) { P.new.clone(h => %h) }
    my $p = mk(:a(1));
    lives-ok { $p.h<a> = 3 }, 'a slurpy hash given to .clone';
}

my %s = a => 1, b => [1, 2];
my $r := %s<a>;
{
    my $p = P.new(h => %s);
    $p.h<a> = 9;
    is %s<a>, 1, '.new does not share an element with a bound variable';
    $r = 5;
    is $p.h<a>, 9, '... in either direction';
    $r = 1;
    is $p.h<b>.elems, 2, 'an aggregate element is still one item';
}
{
    my $p = P.new;
    $p.h = %s;
    $p.h<a> = 9;
    is %s<a>, 1, 'nor does an accessor assignment';
}
{
    B.new(h => %s).h<a> = 9;
    is %s<a>, 1, 'nor does BUILD(:%!h)';
}
{
    my class D { has %.h = %s }
    D.new.h<a> = 9;
    is %s<a>, 1, 'nor does a default';
}
{
    sub f(%h is copy) { %h<a> = 9 }
    f(%s);
    is %s<a>, 1, 'nor does %h is copy';
}
{
    my @s = 1, 2;
    my $e := @s[0];
    sub f(@a is copy) { @a[0] = 9; @a }
    is-deeply [f(@s), @s], [[9, 2], [1, 2]], 'nor does @a is copy';
}
