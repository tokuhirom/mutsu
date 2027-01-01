use Test;

# A private attribute belongs to the class the code is written in, also when an
# atomic operation on it stands in a closure or a block that outlives its method.

plan 40;

class P {
    has $!v = 1;
    has atomicint $!n = 1;
    method cas-c     { -> { cas $!v, 1, 5; $!v } }
    method block-c   { -> { cas $!v, { $_ + 4 }; $!v } }
    method inc-c     { -> { $!n⚛++; ⚛$!n } }
    method add-c     { -> { $!n ⚛+= 4; ⚛$!n } }
    method store-c   { -> { $!n ⚛= 5; ⚛$!n } }
    method in-start  { await start { cas $!v, 1, 5 }; $!v }
    method in-map    { (1,).map({ cas $!v, 1, 5 }).eager; $!v }
    method direct    { cas $!v, 1, 5; $!v }
    method pv { $!v }
    method pn { ⚛$!n }
}
class C is P {
    has $!v = 100;
    has atomicint $!n = 100;
    method cv { $!v }
    method cn { ⚛$!n }
    method call(&c) { c() }
    method own { -> { cas $!v, 100, 105; $!n⚛++; $!v } }
}

for <cas-c block-c> -> $m {
    my $o = C.new;
    is $o."$m"()(), 5, "$m reads what it wrote";
    is "{$o.pv} {$o.cv}", '5 100', "$m writes the parent's attribute";
}
for <inc-c 2 add-c 5 store-c 5> -> $m, $want {
    my $o = C.new;
    is $o."$m"()(), $want, "$m reads what it wrote";
    is "{$o.pn} {$o.cn}", "$want 100", "$m writes the parent's attribute";
}
for <in-start in-map direct> -> $m {
    my $o = C.new;
    $o."$m"();
    is "{$o.pv} {$o.cv}", '5 100', "$m writes the parent's attribute";
}
{
    my $o = C.new;
    $o.call($o.cas-c);
    is "{$o.pv} {$o.cv}", '5 100', "called by a method of the child";
}
{
    my $o = C.new;
    is $o.own()(), 105, "the child's closure reads its own";
    is "{$o.pv} {$o.cv} {$o.pn} {$o.cn}", '1 105 1 101', "the child's closure writes its own";
}

role R {
    has atomicint $!r = 1;
    method r-c { -> { $!r⚛++; ⚛$!r } }
    method r { ⚛$!r }
}
class D does R { }
class E is D { has $!r = 100; method er { $!r } }
{
    my $d = D.new;
    is $d.r-c()(), 2, 'a closure of a role method';
    is $d.r, 2, "it writes the role's attribute";
    my $e = E.new;
    is $e.r-c()(), 2, 'on a child of the class that composed the role';
    is "{$e.r} {$e.er}", '2 100', "it writes the role's attribute there";
    my $m = 5 but R;
    is $m.r-c()(), 2, 'on a value the role is mixed into';
}

# Plain accesses, with a type of the attribute's own in each class.
class Q {
    has Int $!v = 1;
    has Int @!a = 1, 2;
    method set-c { -> { $!v = 6; $!v } }
    method inc-c { -> { $!v++; $!v } }
    method pre-c { -> { ++$!v } }
    method add-c { -> { $!v += 4; $!v } }
    method bad-c { -> { $!v = "x" } }
    method elem-c { -> { @!a[0] = 7; @!a[0]++; @!a.push(3); @!a.join('-') } }
    method qv { $!v }
}
class S is Q {
    has Str $!v = 's';
    has Str @!a = 'p', 'q';
    method set-s { -> { $!v = 't'; $!v } }
    method bad-s { -> { $!v = 5 } }
    method sv { $!v ~ @!a.join('-') }
    method call(&c) { c() }
}
for <set-c 6 inc-c 2 pre-c 2 add-c 5> -> $m, $want {
    my $o = S.new;
    is $o."$m"()(), $want, "$m of a parent's typed attribute";
    is "{$o.qv} {$o.sv}", "$want sp-q", "$m leaves the child's alone";
    $o.set-s()();
    is $o.sv, 'tp-q', "the child's own type holds after $m";
}
{
    my $o = S.new;
    dies-ok { $o.bad-c()() }, "the parent's type is checked";
    dies-ok { $o.bad-s()() }, "the child's type is checked";
    is $o.elem-c()(), '8-2-3', "elements of a parent's array";
    is $o.sv, 'sp-q', "the child's array is left alone";
    is $o.call($o.inc-c), 2, "called by a method of the child";
    is "{$o.qv} {$o.sv}", '2 sp-q', "it steps the parent's attribute";
}
{
    role T { has Int $!t = 1; method t-c { -> { $!t++; $!t } } }
    class U does T { }
    class V is U { has Str $!t = 'v'; method vt { $!t } }
    my $v = V.new;
    is "{$v.t-c()()} {$v.vt}", '2 v', "a role's attribute under a child's";
}
