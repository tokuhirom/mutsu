use Test;

# The left side of `~~ s///` and `~~ tr///` is the container the match assigns
# to, however it is written (#23656).

{ my $x = 'a'; ($x) ~~ s/a/b/;                 is $x, 'b', 'a parenthesised variable'; }
{ my $x = 'a'; ($x) ~~ tr/a/b/;                is $x, 'b', '... with tr///'; }
{ my $x = 'a'; ($x) ~~ s/a/b/ for 1;           is $x, 'b', '... under a statement modifier'; }
{ my @a = <a a>; (@a[0]) ~~ s/a/b/;            is @a, 'b a', 'a parenthesised element'; }
{ my %h = a => 'a'; (%h<a>) ~~ s/a/b/;         is %h<a>, 'b', '... of a hash'; }
{ my $x = 'a'; ($x .= uc) ~~ s/A/b/;           is $x, 'b', 'a mutating method call'; }
{ my $x = 'a'; ($x = 'ca') ~~ s/a/b/;          is $x, 'cb', 'an assignment'; }
{ my $x = 'a'; ($x ~= 'z') ~~ s/a/b/;          is $x, 'bz', 'a compound assignment'; }
{ my $x = 'a'; my $y; ($y // $x) ~~ s/a/b/;    is $x, 'b', 'the right side of //'; }
{ my $x = 'a'; my $y = ''; ($y || $x) ~~ s/a/b/; is $x, 'b', 'the right side of ||'; }
{ my $x = 'a'; (1 ?? $x !! 2) ~~ s/a/b/;       is $x, 'b', 'an arm of ?? !!'; }
{ my $x = 'a'; (do { $x }) ~~ s/a/b/;          is $x, 'b', 'the last value of a do block'; }
{ my $x = 'a'; (my $y := $x) ~~ s/a/b/;        is $x, 'b', 'a binding declaration'; }
{ my $x = 'a'; { (temp $x) ~~ s/a/b/; is $x, 'b', 'temp'; }; is $x, 'a', '... restores the value'; }

{
    my @a = <a b>;
    my $i = 0;
    @a[$i++] ~~ s/a/b/;
    is @a, 'b b', 'an element whose index has a side effect';
    is $i, 1, '... which happens once';
}
{ my @a = [<a b>.Array,]; @a[0][1] ~~ s/b/z/;  is @a[0], 'a z', 'an element of an element'; }

# A variable bound to an element, or a parameter given one, is that element.
{ my @a = <a b>; my $t := @a[0]; $t ~~ s/a/b/; is @a, 'b b', 'a variable bound to an element'; }
{ my @a = <a b>; sub f($t is rw) { $t ~~ s/a/b/ }; f(@a[0]); is @a, 'b b', 'an rw parameter given an element'; }
{ my @a = <a b>; sub f($t is rw) { $t ~~ tr/a/b/ }; f(@a[0]); is @a, 'b b', '... with tr///'; }
{
    my @stored;
    my $p := Proxy.new(FETCH => { 'a' }, STORE => -> $, $v { @stored.push: $v });
    $p ~~ s/a/b/;
    $p ~~ s/z/b/;
    is @stored, 'b', 'a Proxy is stored to when the pattern matched';
}

# A left side that names no container is refused, and only when it matched.
sub f { 'a' }
throws-like { f() ~~ s/a/b/ }, Exception, message => /immutable/, 'the value of a routine';
lives-ok { f() ~~ s/z/b/ }, '... that does not match';
throws-like { my $x = 'a'; ($x ~ 'z') ~~ s/a/b/ }, Exception, message => /immutable/, 'a computed value';
throws-like { my $x = 'a'; ($x, 1) ~~ s/a/b/ }, Exception, message => /immutable/, 'a list';
throws-like { my @a = <a b>; @a ~~ s/a/b/ }, Exception, message => /immutable/, 'an array';
throws-like { my \x = 'a'; x ~~ s/a/b/ }, Exception, message => /immutable/, 'a sigilless value';
lives-ok { 'abc'.uc ~~ s/z/x/ }, 'a method value that does not match';
{
    my $n = 0;
    my class C { method m { $n++; 'a' } }
    C.new.m ~~ s/z/b/;
    is $n, 1, 'the method on the left side is called once';
}

# The new text is assigned, so the declared type is checked.
throws-like { my Int $x = 12; $x ~~ s/1/3/ }, X::TypeCheck::Assignment, 'a typed variable';
throws-like { my Int @a = 1, 2; my $t := @a[0]; $t ~~ s/1/3/ }, X::TypeCheck::Assignment, 'a typed element';
{
    my class C { has Int $.a = 1; method m { $!a ~~ s/1/3/ } }
    throws-like { C.new.m }, X::TypeCheck::Assignment, 'a typed attribute';
}

# The text is the topic's `.Str`.
{
    my class Named { method Str { 'abc' } }
    my $x = Named.new;
    is ($x ~~ S/b/X/), 'aXc', 'S/// asks a class for its Str';
    $x ~~ s/b/X/;
    is $x, 'aXc', '... and so does s///';
}
quietly {
    my $x;
    $x ~~ s/Any/b/;
    nok $x.defined, 'the name of a type object is not its text';
    $x ~~ s/^/b/;
    is $x, 'b', 'an undefined variable substitutes in the empty string';
}

done-testing;
