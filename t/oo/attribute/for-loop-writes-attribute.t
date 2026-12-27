use Test;

# A loop over a scalar attribute binds its parameter to the attribute's own
# container (#24488).
plan 20;

my class A {
    has $.s is rw = 5;
    has $.ro = 5;
    has $.list is rw = (1, 2);
    has Int $.int = 5;
    method raw-private     { for $!s -> \e { e = 3 }; $!s }
    method rw-private      { for $!s <-> $e { $e = 3 }; $!s }
    method is-rw-private   { for $!s -> $e is rw { $e = 3 }; $!s }
    method list-private    { for $!list -> \e { e = 3 }; $!list }
    method block-private   { my &c = { for $!s <-> $e { $e = 3 } }; c(); $!s }
    method many            { for ^3 { for $!s <-> $e { $e++ } }; $!s }
    method kept            { my @c; for $!s -> \e { @c.push: { e++ } }; @c[0]() for ^2; $!s }
    method both-ways       { my @r; for $!s <-> $e { $e = 3; @r.push: $!s; $!s = 8; @r.push: $e }; @r }
    method typed           { for $!int <-> $e { $e = "a" } }
    method copy            { for $!s -> $e is copy { $e = 3 }; $!s }
    method raw-public      { for $.s -> \e { e = 3 }; $!s }
    method rw-public       { for $.s <-> $e { $e = 3 }; $!s }
    method topic-public    { for $.s { $_ = 3 }; $!s }
    method raw-readonly    { for $.ro -> \e { e = 3 }; $!ro }
    method topic-readonly  { for $.ro { $_ = 3 }; $!ro }
    method raw-iterable    { for $.list -> \e { e = 3 } }
    method topic-iterable  { for $.list { $_ = 3 } }
}

is A.new.raw-private, 3, 'for $!s -> \e';
is A.new.rw-private, 3, 'for $!s <-> $e';
is A.new.is-rw-private, 3, 'for $!s -> $e is rw';
is A.new.list-private, 3, 'an attribute that holds a List';
is A.new.block-private, 3, 'from a block in the method';
is A.new.many, 8, 'a loop that runs again';
is A.new.kept, 7, 'a closure keeps the container';
is A.new.both-ways, (3, 8), 'the attribute and the parameter are one container';
dies-ok { A.new.typed }, 'the type of the attribute is checked';
is A.new.copy, 5, 'an "is copy" parameter leaves the attribute alone';

is A.new.raw-public, 3, 'for $.s -> \e writes an "is rw" attribute';
is A.new.rw-public, 3, 'for $.s <-> $e';
is A.new.topic-public, 3, 'for $.s { $_ = 3 }';
is A.new.raw-readonly, 5, 'for $.ro -> \e does not write a read-only attribute';
is A.new.topic-readonly, 5, 'for $.ro { $_ = 3 } does not either';
dies-ok { A.new.raw-iterable }, 'the item of a List attribute cannot be assigned through $.list';
dies-ok { A.new.topic-iterable }, 'nor through the topic';

{
    my class B { has $.s = 5; submethod BUILD { for $!s <-> $e { $e = 3 } } }
    is B.new.s, 3, 'in BUILD';
}
{
    my role R { has $!s = 5; method n { for $!s <-> $e { $e = 3 }; $!s } }
    my class C does R { }
    is C.new.n, 3, 'the attribute of a role';
}
{
    my $a = A.new;
    my $b = $a.clone;
    $a.rw-private;
    is $b.s, 5, 'a clone made before keeps its value';
}
