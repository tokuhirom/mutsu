use Test;

plan 26;

# A store into an element of an array that belongs to an enclosing routine or
# to the file.

sub plain() {
    my @a = 1, 2, 3;
    my sub set($i, $v) { @a[$i] = $v }
    my $answer = set(1, 20);
    set(3, 4);
    ($answer, @a.join(','))
}
is-deeply plain(), (20, '1,20,3,4'), 'a store and an append';
is-deeply plain(), (20, '1,20,3,4'), 'again in a second activation';

{
    my @a = 1, 2;
    my sub set($i, $v) { @a[$i] = $v; Nil }
    set(5, 'x');
    is @a.elems, 6, 'a store past the end sizes the array';
    nok @a[3].defined, 'and leaves holes';
    set(0, Nil);
    nok @a[0].defined, 'Nil resets an element';
    set(0, (1, 2));
    is @a[0].elems, 2, 'a list is one element';
    my @b = @a;
    set(1, 'only @a');
    is @b[1], 2, 'a copy made earlier does not change';
    my @c := @a;
    set(1, 'both');
    is @c[1], 'both', 'an alias does';
}
sub typed() {
    my Int @n = 1, 2;
    my sub set($i, $v) { @n[$i] = $v; Nil }
    set(0, 5);
    my $died = False;
    { set(1, 'no'); CATCH { default { $died = True } } }
    (@n.join(','), $died)
}
is-deeply typed(), ('5,2', True), 'the element type is checked';
sub defaulted() {
    my @d is default(7) = 1, 2;
    my sub set($i, $v) { @d[$i] = $v; Nil }
    set(0, Nil);
    @d[0]
}
is defaulted(), 7, 'a default';
sub bound() {
    my $x = 1;
    my @a = 0, 0;
    @a[0] := $x;
    my sub set($i, $v) { @a[$i] = $v; Nil }
    set(0, 9);
    $x
}
is bound(), 9, 'a store through a bound element';
sub recursive($n) {
    my @a = 0 xx 3;
    my sub set($i, $v) { @a[$i] = $v; Nil }
    set($n, $n);
    my $inner = $n ?? recursive($n - 1) !! '';
    set(0, 'z') if $n == 2;
    @a.join(',') ~ '|' ~ $inner
}
is recursive(2), 'z,0,2|0,1,0|0,0,0|', 'each activation has its own array';
sub shadowed() {
    my @a = 1, 2;
    my sub set($v) { my @a = 7, 8; @a[0] = $v; @a.join(',') }
    set(5) ~ '/' ~ @a.join(',')
}
is shadowed(), '5,8/1,2', 'a variable of the sub with the same name';
sub shaped() {
    my @s[2] = 1, 2;
    my sub set($i, $v) { @s[$i] = $v; Nil }
    set(1, 5);
    my $died = False;
    { set(2, 5); CATCH { default { $died = True } } }
    (@s[1], $died)
}
is-deeply shaped(), (5, True), 'a shaped array keeps its bounds';
sub natives() {
    my int @i = 1, 2;
    my sub set($i, $v) { @i[$i] = $v; Nil }
    set(1, 5);
    @i.join(',')
}
is natives(), '1,5', 'a native array';
sub linked() {
    my @next = 0 xx 4;
    my @prev = 0 xx 4;
    my sub link($p, $n) { @next[$p] = $n; @prev[$n] = $p; Nil }
    link($_, $_ + 1) for ^3;
    @next.join(',') ~ '/' ~ @prev.join(',')
}
is linked(), '1,2,3,0/0,0,1,2', 'two arrays in one sub';
sub index-forms() {
    my @a = 1, 2, 3;
    my sub at-end($v) { @a[*-1] = $v; Nil }
    my sub by-text($v) { @a['1'] = $v; Nil }
    my sub two() { @a[0, 1] = 8, 9; Nil }
    at-end(5);
    by-text(6);
    my $first = @a.join(',');
    two();
    $first ~ '/' ~ @a.join(',')
}
is index-forms(), '1,6,5/8,9,5', 'other subscripts';

my @file = 1, 2, 3;
sub set-file($i, $v) { @file[$i] = $v }
is set-file(0, 10), 10, 'an array of the file: the value';
is @file.join(','), '10,2,3', 'and the array';
class C { method set($i, $v) { @file[$i] = $v; self } }
C.set(1, 20).set(3, 40);
is @file.join(','), '10,20,3,40', 'from a method';
my Str @names = <a b>;
sub set-name($i, $v) { @names[$i] = $v; Nil }
set-name(1, 'c');
is @names.join(','), 'a,c', 'a typed array of the file';
dies-ok { set-name(0, 1) }, 'whose element type is checked';
constant @fixed = 1, 2;
sub set-fixed() { @fixed[0] = 5 }
dies-ok { set-fixed() }, 'a constant list refuses';
is @fixed[0], 1, 'and keeps its element';
sub replaced() {
    my @a = 1, 2;
    my sub set($i, $v) { @a[$i] = $v; Nil }
    set(0, 3);
    @a = 7, 8, 9;
    set(1, 4);
    @a.join(',')
}
is replaced(), '7,4,9', 'after a new list was assigned';
{
    my @a = 1, 2, 3;
    my @seen;
    my sub set($i, $v) { @a[$i] = $v; Nil }
    for @a -> $e { @seen.push($e); set(2, 30) }
    is @seen.join(','), '1,2,30', 'a store during an iteration';
}
