use Test;

# `Attribute.set_value` on a native integer attribute stores the value
# wrapped to the attribute's width, as any native store does
# (Binary::Structured binds a `uint8` 255 into an `int8` attribute).

plan 5;

class C {
    has int8   $.d;
    has int16  $.e;
    has uint8  $.u;
    has int    $.i;
}

my $c = C.new;
sub attr($name) { C.^attributes.first(*.name eq $name) }

attr('$!d').set_value($c, (my $ = 255));
is $c.d, -1, 'int8 wraps 255 to -1';

attr('$!e').set_value($c, 65535);
is $c.e, -1, 'int16 wraps 65535 to -1';

attr('$!u').set_value($c, -1);
is $c.u, 255, 'uint8 wraps -1 to 255';

my uint8 $byte = 200;
attr(q{$!d}).set_value($c, (my $ = $byte));
is $c.d, -56, 'a uint8 value bound into an int8 attribute';

attr('$!i').set_value($c, 42);
is $c.i, 42, 'a full-width int stores the value';
