use Test;

# An inner block's `my $name` is its own variable: declaring it, typed or
# not, leaves the enclosing same-named variable's constraint as it was
# (#21717).

sub str-if() { my str $name = 'a'; if 1 { my $name = 1 }; $name = 5; $name }
throws-like { str-if() }, Exception, 'native str keeps its type after an if block shadows it';
sub int-if() { my int $name = 1; if 1 { my $name = 'x' }; $name = 'y'; $name }
throws-like { int-if() }, Exception, 'native int keeps its type after an if block shadows it';
sub num-for() { my num $name = 1e0; for 1 { my $name = 1 }; $name = 'x'; $name }
throws-like { num-for() }, Exception, 'native num keeps its type after a for block shadows it';
sub int-bare() { my int $name = 1; { my $name = 'x' }; $name = 'y'; $name }
throws-like { int-bare() }, Exception, 'native int keeps its type after a bare block shadows it';
sub typed-inner() { my $name = 1; if 1 { my Int $name = 2 }; $name = 'text'; $name }
is typed-inner(), 'text', 'an inner typed shadow leaves no constraint on the outer variable';
sub str-ok() { my str $name = 'a'; if 1 { my $name = 1 }; $name = 'b'; $name }
is str-ok(), 'b', 'a matching store still works after the shadow';
sub inner-own() { my Int $name = 1; my $r; if 1 { my $name = 'x'; $name = 'y'; $r = $name }; $r }
is inner-own(), 'y', 'the untyped inner variable takes any value';

done-testing;
