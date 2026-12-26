use Test;

# An element bound to a Proxy is read and written through it.

plan 22;

my $v = 5;
sub proxy() is raw { Proxy.new(FETCH => { $v }, STORE => -> $, $new { $v = $new }) }

{
    my @a;
    @a[0] := proxy;
    @a[0]++;
    is $v, 6, '@a[0]++ stores through the Proxy';
    is ++@a[0], 7, '++@a[0] answers the new value';
    is @a[0]--, 7, '@a[0]-- answers the old value';
    is $v, 6, '... and stores the new one';
    my &step = { @a[0]++ };
    step;
    is $v, 7, 'in a closure too';
    my %h;
    %h<x> := proxy;
    %h<x>++;
    is $v, 8, '%h<x>++ stores through the Proxy';
    %h<x> max= 30;
    is $v, 30, '%h<x> max= 30 too';
}

$v = 5;
my %p;
%p<a> := proxy;
is (%p<a> max 7), 7, 'max reads the Proxy on the left';
is (7 max %p<a>), 7, 'max reads the Proxy on the right';
is (%p<a> min 7), 5, 'min';
is (%p<a> cmp 7), Less, 'cmp';
is (7 cmp %p<a>), More, 'cmp on the right';
is (%p<a> before 7), True, 'before';
is (%p<a> after 7), False, 'after';
is (%p<a> coll 7), Less, 'coll';
is (%p<a> unicmp 7), Less, 'unicmp';
is (7 ... %p<a>), (7, 6, 5), 'the end of a sequence';
is (%p<a> ... 7), (5, 6, 7), 'the start of a sequence';
is (7 xx %p<a>), (7, 7, 7, 7, 7), 'the count of xx';
is-deeply (7 (|) %p<a>), set(5, 7), 'a set operator';
is (%p<a> but role { method hi { 'hi' } }).hi, 'hi', 'but mixes into the value';
is (%p<a> but role { }) + 1, 6, '... which still is the number';
