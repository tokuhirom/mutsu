use Test;

# `$OUR::x` handed on as a container is the package's variable, also when the
# store happens in another package or routine (#24833).
plan 14;

our $x = 3;
our @a = 1, 2;
our %h;
sub inc($v is rw) { $v++ }
sub set-named(:$v! is rw) { $v = 8 }
sub set-raw(\v) { v = 7 }

inc($OUR::x);
is $x, 4, 'an "is rw" argument';
set-named(v => $OUR::x);
is $x, 8, 'a named "is rw" argument';
set-raw($OUR::x);
is $x, 7, 'a sigilless argument';
{
    my &f = { inc($OUR::x) };
    f();
    is $x, 8, 'from a closure';
}
{
    my $x = 20;
    inc($OUR::x);
    is $x, 20, 'a lexical of the same name is left alone';
}
is $x, 9, '... and the package variable is written';
{
    my $r := $OUR::x;
    $r = 1;
    is $x, 1, 'the source of a binding';
}
{
    my %e;
    %e<k> := $OUR::x;
    %e<k> = 2;
    is $x, 2, 'the source of an element binding';
}
{
    $x = "a";
    $OUR::x ~~ s/a/b/;
    is $x, "b", 'the target of a substitution';
}
{
    my @r := @OUR::a;
    @r.push: 3;
    is-deeply @a, [1, 2, 3], 'an array';
}

package P {
    our $x = 3;
    sub inc($v is rw) { $v++ }
    our sub t { inc($OUR::x); $x }
}
is P::t(), 4, 'inside a package';
inc($OUR::P::x);
is $P::x, 5, 'through a nested package name';

module M {
    module N {
        our $x = 3;
        our sub t { inc($OUR::x); $x }
    }
}
is M::N::t(), 4, 'inside a nested module';

class C {
    our $x = 3;
    method t { inc($OUR::x); $x }
}
is C.t, 4, 'inside a class';
