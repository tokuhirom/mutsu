use Test;

plan 15;

# A routine that is not `is rw` answers a value, not the container it read
# last, wherever in its body the value comes from (#24580).
my class A { has $.x = 1; method m is rw { $!x } }

sub kept(&f) {
    my $a = A.new;
    my $r := f($a);
    $a.m = 5;
    $r
}

is kept(sub ($h) { $h.m }), 1, 'a call in tail position';
is kept(sub ($h) { return $h.m }), 1, 'return';
is kept(sub ($h) { if 1 { $h.m } }), 1, 'if';
is kept(sub ($h) { given 1 { $h.m } }), 1, 'given';
is kept(sub ($h) { do { $h.m } }), 1, 'do';
is kept(sub ($h) { 1 ?? $h.m !! 2 }), 1, 'a ternary';
is kept(sub ($h) { ($h.m) }), 1, 'parentheses';
is kept(sub ($h) { 0 || $h.m }), 1, 'a short-circuit operator';

is kept(sub ($h) is rw { $h.m }), 5, 'an `is rw` routine answers the container';
is kept(sub ($h) is rw { if 1 { $h.m } }), 5, '... from an if';
is kept(sub ($h) is rw { return-rw $h.m }), 5, '... with return-rw';

{
    my $a = A.new;
    my \r = do { $a.m };
    $a.m = 5;
    is r, 5, 'a do block outside a routine still answers the container';
}
{
    my @a = 1, 2;
    sub f { @a[0] = 5 }
    my $r := f();
    @a[0] = 2;
    is $r, 5, 'an assignment in tail position';
}
{
    my %h = a => 1;
    sub f { with 1 { %h<a> } }
    my $r := f();
    %h<a> = 2;
    is $r, 1, 'a hash element from a with';
}
{
    my $x = 1;
    sub f { do { $x } }
    my $r := f();
    $x = 2;
    is $r, 1, 'a variable from a do block';
}
