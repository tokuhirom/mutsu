use Test;

# A method's read of a script mainline `my` goes through the binding its
# capture installs in the method frame; the read memo serves it across
# calls (#18274). Every write and rebind must still be seen.

plan 7;

my $base = 3;
my $count = 0;

class C {
    method m($x) { $x + $base }
    method bump() { $count++; $count }
    method rb() { my $t = 9; $base := $t; $base }
}

my $c = C.new;
is $c.m(1), 4, 'a method reads the mainline lexical';
$base = 10;
is $c.m(1), 11, 'a later mainline assignment is seen';
is $c.bump + $c.bump, 3, 'a method increments the mainline lexical';
is $count, 2, 'the increment is visible in the mainline';
is $c.rb, 9, 'a rebind in the method is seen by its own read';
is $c.m(0), 9, 'the rebind is seen by the next call';

sub outer() { my $v = 5; my class L { method g { $v } }; L.new.g + L.new.g }
is outer(), 10, "a routine's class reads the routine's lexical";
