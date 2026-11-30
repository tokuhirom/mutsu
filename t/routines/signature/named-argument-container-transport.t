use Test;

plan 7;

class F { method cap(|c) { c<x> = 10 } }
my $method_source = 1;
F.cap(:x($method_source));
is $method_source, 10, 'method capture writes through a named caller variable';

my $literal_source = 1;
my $capture = \(:x($literal_source));
$capture<x> = 14;
is $literal_source, 14, 'named capture literal writes through its element';
is $capture<x>, 14, 'named capture still reads the assigned value';

sub write_element(:$x! is rw) { $x = 15 }
my %source = x => 1;
write_element(:x(%source<x>));
is %source<x>, 15, 'named hash element reaches an is rw parameter';

sub wrapped(:$x! is rw) { $x = 11 }
&wrapped.wrap(-> |c { callsame });
my $wrapped_source = 1;
wrapped(:x($wrapped_source));
is $wrapped_source, 11, 'wrapped is rw routine keeps the named container';

sub cap(|c) { c<x> = 12 }
my $ordered = 1;
F.cap(:x($ordered));
cap(:x($ordered));
is $ordered, 12, 'a method call does not detach a later sub capture';

my $positional_source = 1;
my $positional_capture = \($positional_source);
$positional_capture[0] = 17;
is $positional_source, 17, 'positional capture still writes through';
