use Test;

# A container of a coercion type checks and converts what is stored through
# another name of it, as it does under its own; and a Failure an assignment
# stores is not thrown by the statement.

plan 22;

{
    my Int(Str) $x = '1';
    my $y := $x;
    throws-like { $y = 2.5 }, X::TypeCheck::Assignment, 'an alias refuses a Rat for Int(Str)';
    is-deeply $x, 1, '... and the value stays';
    $y = '7';
    is-deeply $x, 7, '... converts a Str';
    $y = 'q';
    is $x.^name, 'Failure', '... and stores the Failure of a bad one';
    $x.so;
}
{
    my Int(Str) @a = '1';
    my $y := @a[0];
    throws-like { $y = 2.5 }, X::TypeCheck::Assignment, 'an element refuses a Rat';
    $_ = 'q' for @a[0];
    is @a[0].^name, 'Failure', '... and a loop stores the Failure';
    @a[0].so;
}
{
    class A { has Int(Str) $.x is rw = '1' }
    my $o = A.new;
    throws-like { $o.x += 1.5 }, X::TypeCheck::Assignment, 'an attribute refuses a Rat from +=';
    is-deeply $o.x, 1, '... and stays';
    my $y := $o.x;
    throws-like { $y = 2.5 }, X::TypeCheck::Assignment, '... and through an alias';
    $y = '5';
    is-deeply $o.x, 5, '... which converts a Str';
    class B { has Int() $.x is rw = 1 }
    my $b = B.new;
    $b.x += 1.5;
    is-deeply $b.x, 2, 'Int() takes any number';
}
{
    my $x = 1;
    $x &&= Failure.new('a');
    is $x.^name, 'Failure', '$x &&= Failure';
    $x.so;
    my $u;
    $u //= Failure.new('a');
    is $u.^name, 'Failure', '$u //= Failure';
    $u.so;
    my @a = 1;
    @a[0] andthen= Failure.new('a');
    is @a[0].^name, 'Failure', '@a[0] andthen= Failure';
    @a[0].so;
    my %h;
    %h<a><b> ||= Failure.new('a');
    is %h<a><b>.^name, 'Failure', '%h<a><b> ||= Failure';
    %h<a><b>.so;
    my $m = 1;
    $m &&= Failure.new('a') if 1;
    is $m.^name, 'Failure', '... with a modifier';
    $m.so;
    my $p = 1;
    ($p &&= Failure.new('a'));
    is $p.^name, 'Failure', '... in parentheses';
    $p.so;
    my $q = 1;
    if 1 { $q &&= Failure.new('a') }
    is $q.^name, 'Failure', '... at the end of an `if` block';
    $q.so;
    my Int(Str) @i = '1';
    @i[0] ~= 'z';
    is @i[0].^name, 'Failure', '... from a coercion';
    @i[0].so;
}
{
    my $x = 1;
    throws-like { $x += Failure.new('boo') }, X::AdHoc, message => 'boo', 'an operator that uses the Failure throws';
    throws-like { use fatal; $x &&= Failure.new('boo'); 1 }, X::AdHoc, message => 'boo', '`use fatal` throws';
    is $x, 1, '... before the store';
}
