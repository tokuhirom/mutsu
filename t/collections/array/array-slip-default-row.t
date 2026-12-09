use Test;

# .Slip of an array fills its holes with the array's `is default` value, on
# every call route; an element assigned `Any` explicitly is no hole.

my @a is default(42);
@a[3] = 1;
is @a.Slip.raku, 'slip(42, 42, 42, 1)', '.Slip of an `is default` array';
is (|@a).raku, 'slip(42, 42, 42, 1)', 'prefix |';
my $x = @a;
is $x.Slip.raku, 'slip(42, 42, 42, 1)', '.Slip through a scalar';
my $m = 'Slip';
is @a."$m"().raku, 'slip(42, 42, 42, 1)', 'dynamic .Slip';

my @b;
@b[2] = 5;
is @b.Slip.raku, 'slip(Any, Any, 5)', 'no default: holes are Any';

my @c is default(7);
@c[1] = Any;
is @c.Slip.raku, 'slip(7, Any)', 'an assigned Any is kept';

done-testing;
