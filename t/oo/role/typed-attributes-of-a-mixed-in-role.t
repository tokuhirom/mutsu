use Test;

# The attributes a role brings to a value that is no object (#25505).

plan 9;

{
    my role R { has $!w = 1; method up { cas $!w, { $_ + 1 }; $!w } }
    my $o = 5 but R;
    is $o.up ~ $o.up, '23', 'cas starts from the value of the attribute';
}
{
    my role R { has atomicint $!w = 1; method up { $!w⚛++; $!w } }
    my $o = "a" but R;
    is $o.up ~ $o.up, '23', 'an atomic increment';
}
{
    my role R { has Int $!w = 1; method set($v) { $!w = $v; $!w } }
    is (5 but R).set(3), 3, 'a value of the declared type';
    throws-like { (5 but R).set('q') }, X::TypeCheck::Assignment, 'another one', message => /'expected Int but got Str'/;
}
{
    my role R[::X] { has X $!w; method set($v) { $!w = $v; $!w } }
    is (5 but R[Int]).set(3), 3, 'a type parameter';
    throws-like { (5 but R[Int]).set('q') }, X::TypeCheck::Assignment, '... names the argument', message => /'expected Int but got Str'/;
    throws-like { (5 but R[Str]).set(5) }, X::TypeCheck::Assignment, '... of each composition', message => /'expected Str but got Int'/;
}
{
    my role R { has Int $!w = 4; method unset { $!w = Nil; $!w } }
    is-deeply (5 but R).unset, Int, 'Nil';
    my role D { has Int:D $!w = 4; method unset { $!w = Int; $!w } }
    throws-like { (5 but D).unset }, X::TypeCheck::Assignment, 'a smiley';
}
