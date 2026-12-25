use Test;

# A method that only writes a variable of its `my class` body, in a routine
# (#23708).

plan 13;

sub pre-inc { my class F { my $x = 10; method inc { ++$x } }; F.inc }
is pre-inc(), 11, '++$x';
is pre-inc(), 11, 'the variable starts over with the next call';

sub twice { my class F { my $x = 10; method inc { ++$x } }; F.inc; F.inc }
is twice(), 12, 'two calls of the method share the variable';
is twice(), 12, 'and again';

sub post-inc { my class F { my $x = 10; method inc { $x++; $x } }; F.inc }
is post-inc(), 11, '$x++';
sub compound { my class F { my $x = 10; method inc { $x += 5; $x } }; F.inc }
is compound(), 15, '$x += 5';

sub no-init { my class F { my $x; method inc { ++$x } }; F.inc }
is no-init(), 1, 'a variable without an initializer';
is no-init(), 1, 'starts over too';

sub two-methods { my class F { my $x = 1; method set { $x = 5 }; method get { $x } }; F.set; F.get }
is two-methods(), 5, 'one method writes, another reads';

sub in-build { my class F { my $built = 0; submethod BUILD { $built++ }; method count { $built } }; F.new; F.new; F.count }
is in-build(), 2, 'a write in BUILD';

sub escapes { my class F { my $x = 10; method inc { ++$x } }; F }
my \A = escapes();
is A.inc, 11, 'the class outlives the call';
is A.inc, 12, 'with its variable';

sub outer-var { my $n = 3; my class F { method dec { --$n } }; F.dec; $n }
is outer-var(), 2, "a variable of the routine";
