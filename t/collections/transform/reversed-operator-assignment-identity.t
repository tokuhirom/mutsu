use Test;

# `$x [Rop]= $y` with an undefined `$x` starts from the zero-argument value of
# the operator that is reversed, without a warning.

plan 20;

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

# In a method, `$.v` stands for the accessor.
{
    my class C {
        has $.v is rw = 13;
        method reversed() { $.v [R-]= 5; $!v }
        method word()     { $.v [mod]= 5; $!v }
        method answered() { my $r = ($.v [R-]= 5); "$r $!v" }
    }
    is C.new.reversed, -8, '$.v [R-]= 5 in a method';
    is C.new.word, 3, '$.v [mod]= 5 in a method';
    is C.new.answered, '-8 -8', '... as an expression';
}

# Without `is rw` the operator answers, and the attribute stays.
{
    my class C {
        has $.v = 13;
        method reversed() { "{ $.v [R-]= 5 } $!v" }
        method word()     { "{ $.v mod= 5 } $!v" }
    }
    is C.new.reversed, '-8 13', '$.v [R-]= 5 of a read-only attribute';
    is C.new.word, '3 13', '$.v mod= 5 of a read-only attribute';
}

{
    my $v;
    $v [R%%]= 3;
    ok $v.exception ~~ X::Numeric::DivideByZero, '[R%%]= divides by the undefined value';
    $v.so;
    my Int $typed;
    throws-like { $typed [R%%]= 3 }, X::TypeCheck::Assignment, '... which an Int variable refuses';
}
