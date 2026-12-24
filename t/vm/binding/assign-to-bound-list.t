use v6;
use Test;

# `my @q := (1, 2)` binds the List itself, so `@q = 4` is `List.STORE`: it
# assigns into the elements, and an element that is no container refuses (#23448).

plan 7;

sub refuses(&code, Str $what, Str $desc) {
    throws-like &code, X::Assignment::RO, message => "Cannot modify an immutable $what", $desc;
}

subtest 'a bound List refuses, naming its first bare element' => {
    plan 12;
    my @q := (1, 2);
    refuses { @q = 4 }, 'Int (1)', 'statement';
    refuses { my $r = (@q = 4) }, 'Int (1)', 'value context';
    refuses { @q = () }, 'Int (1)', 'an empty list';
    refuses { @q = @q }, 'Int (1)', 'itself';
    refuses { (@q) = 4, 5 }, 'Int (1)', 'list assignment';
    refuses { @q .= map(* + 1) }, 'Int (1)', '.=';
    refuses { (1, 2).map({ @q = 4 }).eager }, 'Int (1)', 'the last statement of a map block';
    is-deeply @q, (1, 2), 'the List is unchanged';
    my @s := <a b>;
    refuses { @s = 4 }, 'Str (a)', 'a Str element';
    my @t := (Int, 3);
    refuses { @t = 4 }, "'Int' type object", 'a type object element';
    my @l := slip(1, 2);
    refuses { @l = 4 }, 'Int (1)', 'a Slip';
    my @m := (1, 2).map(* + 1).List;
    refuses { @m = 4 }, 'Int (2)', 'a List that is not read yet';
}

subtest 'a Range and a Blob are refused whole' => {
    plan 3;
    my @r := 1..3;
    refuses { @r = 4 }, 'Range (1..3)', 'Range';
    is-deeply @r, 1..3, 'the Range is unchanged';
    my @b := Blob.new(1, 2);
    refuses { @b = 4 }, 'Blob (Blob:0x<01 02>)', 'Blob';
}

subtest 'containers in the List take the values' => {
    plan 10;
    my ($a, $b) = 1, 2;
    my @q := ($a, $b);
    @q = $b, $a;
    is-deeply ($a, $b), (2, 1), 'the values are read before the first store';
    @q = 7;
    is $a, 7, 'the first element';
    is-deeply $b, Any, 'an element without a value is reset';
    my Int $i = 3;
    my @i := ($i,);
    throws-like { @i = 'x' }, X::TypeCheck::Assignment, 'the type of the element is checked';
    @i = ();
    is-deeply $i, Int, 'reset to the type object';
    my $c = 5;
    my @half := ($c, 2);
    refuses { @half = 1, 3 }, 'Int (2)', 'dies on the bare element';
    is $c, 1, 'after storing into the element in front of it';
    my @rest := (my $x, my @y, my $z);
    @rest = 1, 2, 3;
    is-deeply @y, [2, 3], 'an Array takes the values that are left';
    my @nested := ((my $n, my $m), my $o);
    @nested = 1, 2, 3;
    is-deeply ($n, $m, $o), (1, 2, 3), 'a nested List stores into its own elements';
    my @empty := ();
    @empty = 4;
    is-deeply @empty, (), 'an empty List stays empty';
}

subtest 'parameters' => {
    plan 5;
    sub f(@p) { @p = 3; @p }
    refuses { f((1, 2)) }, 'Int (1)', 'a List argument';
    refuses { f(1..3) }, 'Range (1..3)', 'a Range argument';
    is-deeply f([1, 2]), [3], 'an Array argument';
    sub copy(@p is copy) { @p = 3; @p }
    is-deeply copy((1, 2)), [3], 'is copy';
    sub slurpy(*@p) { @p = 3; @p }
    is-deeply slurpy(1, 2), [3], 'slurpy';
}

subtest 'attributes' => {
    plan 4;
    class A {
        has @.a is rw;
        method bind { @!a := (1, 2); self }
        method set { @!a = 4 }
    }
    my $o = A.new.bind;
    refuses { $o.set }, 'Int (1)', 'from another method';
    refuses { $o.a = 4 }, 'Int (1)', 'through the accessor';
    is-deeply $o.a, (1, 2), 'unchanged';
    my $p = A.new(a => (1, 2));
    $p.a = 4;
    is-deeply $p.a, [4], 'an Array attribute is assigned';
}

subtest 'constants and is List' => {
    plan 5;
    constant @c = 1, 2;
    refuses { @c = 5 }, 'Int (1)', 'a constant List';
    constant @d = [1, 2];
    @d = 5;
    is-deeply @d, [5], 'a constant Array is assignable';
    constant %h = { a => 1 };
    %h = b => 2;
    is-deeply %h, { b => 2 }, 'a constant Hash is assignable';
    my @l is List = 1, 2;
    refuses { @l = 3 }, 'Int (1)', 'is List';
    is-deeply @l, (1, 2), 'unchanged';
}

subtest 'other bindings' => {
    plan 2;
    my @q := (1, 2);
    @q := [4];
    @q = 5;
    is-deeply @q, [5], 'an Array bound later is assignable';
    our @o := (1, 2);
    refuses { @o = 4 }, 'Int (1)', 'our';
}
