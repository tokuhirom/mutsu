use Test;

# `$x [Rop]= $y` with an undefined `$x` starts from the zero-argument value of
# the operator that is reversed, without a warning.

plan 13;

my @warnings;
CONTROL { when CX::Warn { @warnings.push: .message; .resume } }

{ my $v; $v [R-]= 5; is $v, 5, 'R-' }
{ my Numeric $v; $v [R-]= 5; is $v, 5, 'R- of a typed variable' }
{ my $v; $v [R+]= 5; is $v, 5, 'R+' }
{ my $v; $v [R*]= 5; is $v, 5, 'R*' }
{ my $v; $v [R**]= 5; is $v, 5, 'R**' }
{ my $v; $v [R~]= 5; is $v, '5', 'R~' }
{ my $v; $v [RR-]= 5; is $v, -5, 'RR-' }
{ my @a; @a[0] [R-]= 5; is-deeply @a, [5], 'an element of an array' }
{ my %h; %h<a> [R*]= 5; is-deeply %h, %(a => 5), 'an element of a hash' }
is @warnings.elems, 0, 'none of them warns';

{ my $v; throws-like { $v [R/]= 5 }, Exception, 'R/ has no such value', message => /'zero-arg'/ }
{ my $v; throws-like { $v [R%]= 5 }, Exception, 'nor has R%', message => /'zero-arg'/ }
{ my $v = 3; $v [R-]= 5; is $v, 2, 'a defined variable' }
