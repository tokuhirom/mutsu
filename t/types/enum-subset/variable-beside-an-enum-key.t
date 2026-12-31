use Test;

# `$cc` and the key `cc` of a `my enum` are two names: a block that declares
# the enum still reads and writes the `$cc` around it.

plan 26;

{ my $cc = 0; my &f = { $cc = 2; my enum E <a cc x>; 3 }; f; is $cc, 2, 'a write before the enum' }
{ my $cc = 0; my &f = { my enum E <a cc x>; $cc = 2; 3 }; f; is $cc, 2, 'a write after the enum' }
{ my $cc = 0; my &f = { $cc = 2; my enum <a cc x>; 3 }; f; is $cc, 2, 'a nameless enum' }
{ my $cc = 0; my &f = { { $cc = 2; my enum E <a cc x>; Nil }; 2 }; f; is $cc, 2, 'an inner block' }
{ my $cc = 0; { $cc = 2; my enum E <a cc x>; 3 }(); is $cc, 2, 'a block called at once' }
{
    my $cc = 0;
    my &f = { my enum E <a cc x>; my &g = { $cc++; cc }; g };
    is f.Int, 1, 'the key in a closure';
    is $cc, 1, 'the variable in a closure';
}
{
    my $cc = 0;
    my &f = { my enum E <a cc x>; my &g = { cc }; g };
    is f.Int, 1, 'a closure that names only the key';
    is $cc, 0, 'no write';
}
{
    my $cc = 5;
    my &f = { my enum E <a cc x>; $cc };
    is f, 5, 'a read';
    $cc = 6;
    is f, 6, 'a read after a change';
}
{
    sub mk { my $cc = 0; my &c = { my enum E <a cc x>; ++$cc }; &c }
    my &a = mk; my &b = mk;
    a; a;
    is a, 3, 'one closure';
    is b, 1, 'another of the same code';
}
{
    my $cc = 0;
    my @r = gather for 1..2 { $cc++; my enum E <a cc x>; take cc.Int };
    is @r, [1, 1], 'a gather takes the key';
    is $cc, 2, 'and writes the variable';
}
{
    my $cc = 0;
    is (1..3).map({ $cc += $_; my enum E <a cc x>; cc.Int }), (1, 1, 1), 'a map answers the key';
    is $cc, 6, 'and writes the variable';
}
{ my $cc = 0; await start { $cc = 4; my enum E <a cc x>; cc }; is $cc, 4, 'a start block' }
{
    my enum F <cc d>;
    my $cc = 9;
    my &f = { my enum E <a cc x>; cc.Int + $cc++ };
    is f, 10, 'the inner key';
    is cc.Int, 0, 'the outer key';
    is $cc, 10, 'the variable beside both';
}
{ my $cc = 0; my &f = { my enum E <a cc x>; my $cc = 7; $cc++; $cc ~ cc }; is f, '8cc', 'an own variable'; is $cc, 0, 'leaves the outer one' }
{
    my $cc = 0; my @got;
    my $s = supply { my enum E <a cc x>; whenever Supply.from-list(1, 2) { $cc += $_; emit cc.Int } };
    $s.tap({ @got.push($_) });
    is @got, [1, 1], 'a supply emits the key';
    is $cc, 3, 'and writes the variable';
}
{ my $cc = 0; my &f = { my enum E <a cc x>; sub g { $cc++ }; g; g; cc }; f; is $cc, 2, 'a sub in the block' }
