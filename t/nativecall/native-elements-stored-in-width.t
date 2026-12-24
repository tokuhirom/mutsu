use Test;

# A native element takes a value in its width, whichever way it is stored, and
# refuses an integer that does not fit 64 bits (#23510).

plan 32;

my $big = 2 ** 70;
my $refusal = 'Cannot unbox 71 bit wide bigint into native integer. Did you mix int and Int or literals?';

{
    my int8 @a[2];
    @a[0] = 300;
    is @a[0], 44, 'an element of a shaped array';
    @a[0, 1] = 300, 301;
    is @a.list, (44, 45), 'a slice of one';
    my uint8 @u[2];
    @u[0] = -1;
    is @u[0], 255, 'an unsigned one';
    @u.ASSIGN-POS(1, 300);
    is @u[1], 44, 'ASSIGN-POS';
    my int16 @m[2;2];
    @m[0;1] = 70000;
    is @m[0;1], 4464, 'an element of a multi-dimensional array';
    @m.ASSIGN-POS(1, 1, 70000);
    is @m[1;1], 4464, 'ASSIGN-POS with two indices';
    @m[1;0] -= 40000;
    is @m[1;0], 25536, 'a compound assignment';
    my num32 @n[1];
    @n[0] = 1.2e0;
    is @n[0], 1.2000000476837158e0, 'a num32 element';
}

{
    my int8 @a = 1, 2;
    @a[0 .. 1] = 300, 301;
    is @a.list, (44, 45), 'a slice of a plain array';
    my $a = array[int8].new(300, 2);
    is $a[0], 44, 'an argument of array[int8].new';
    $a[1] = 300;
    is $a[1], 44, 'an element of an array in a scalar';
    is array[int8].new(:shape(2), 300, 2)[0], 44, 'a shaped array[int8].new';
    sub store(@x) { @x[0] = 301 }
    store(@a);
    is @a[0], 45, 'an element of a parameter';

    class Holder {
        has int8 @.x;
        method set { @!x = 300, 2 }
        method store { @!x[1] = 301 }
    }
    my $h = Holder.new;
    $h.set;
    is $h.x[0], 44, 'an assignment to an attribute';
    $h.store;
    is $h.x[1], 45, 'an element of an attribute';
    is ($h.x[0] = 302), 302, 'the assignment answers the value assigned';
    is $h.x[0], 46, 'and stores it through the accessor';
    $h.x.push(300);
    is $h.x[2], 44, 'a push through the accessor';
}

{
    my int @a;
    throws-like { @a[0] = $big }, Exception, message => $refusal, 'an element';
    throws-like { @a.push($big) }, Exception, message => $refusal, '.push';
    throws-like { @a.push(1, $big) }, Exception, message => $refusal, '.push of two';
    throws-like { @a.unshift($big) }, Exception, message => $refusal, '.unshift';
    my int8 @n[2];
    throws-like { @n[0] = $big }, Exception, message => $refusal, 'a narrow element';
    throws-like { my int8 $x = $big }, Exception, message => $refusal, 'a narrow scalar';
    throws-like { my int8 $x = 5; $x = $big }, Exception, message => $refusal, 'later too';
    sub f(int8 $x) { $x }
    throws-like { f($big) }, Exception, message => $refusal, 'a narrow parameter';
    my uint8 $u = 2 ** 64 - 1;
    is $u, 255, 'an unsigned one takes 64 bits';
}

{
    is '527185873204288330018490127564941676320561'.uint32, 286332721, 'a long string';
    is '527185873204288330018490127564941676320561'.int64, -6843890236811831503, 'in 64 bits';
    is ' 12 '.uint8, 12, 'a string with blanks';
    is '0x1FF'.uint8, 255, 'a hexadecimal string';
    is '4294967297'.uint32, 1, 'a string past the width';
}
