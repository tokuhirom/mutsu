use Test;

# A parameterized type constraint's argument names what the checking scope
# binds it to: under `my constant Int = Str`, `R[Int]` means `R[Str]`, as on
# rakudo (#21586). Outside that scope `R[Int]` keeps meaning `R[Int]`.

plan 9;

role R[::T] { }
class C does R[Int] { }
class D does R[Str] { }

{
    my constant Int = Str;

    sub ret($x --> R[Int]) { $x }
    is ret(D.new).^name, 'D', 'a return constraint sees the rebound argument';
    throws-like { ret(C.new) }, X::TypeCheck::Return,
        'and refuses what composed the global type';

    sub par(R[Int] $x) { $x.^name }
    is par(D.new), 'D', 'a parameter constraint sees the rebound argument';
    throws-like { par(C.new) }, X::TypeCheck::Binding::Parameter,
        'and refuses what composed the global type';

    my R[Int] $v = D.new;
    is $v.^name, 'D', 'a variable constraint sees the rebound argument';
    throws-like { my R[Int] $w = C.new }, X::TypeCheck::Assignment,
        'and refuses what composed the global type';

    nok C.new ~~ R[Int], 'a smartmatch sees the rebound argument';
}

ok C.new ~~ R[Int], 'outside the scope the argument is the global type';
sub outer-ret($x --> R[Int]) { $x }
is outer-ret(C.new).^name, 'C', 'and a return constraint there accepts it';
