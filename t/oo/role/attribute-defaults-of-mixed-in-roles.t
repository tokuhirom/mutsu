use Test;

# Attributes a role brings to a value it is mixed into, and the `is default`
# of an attribute whose name another class uses too (#25505).

plan 44;

# --- is default(...)
{
    role Dflt {
        has $!p is default(7) = 1;
        has $.q is rw is default(8) = 1;
        has @!l is default(9);
        has %!h is default(10);
        method p { $!p = Nil; $!p }
        method block { { $!p = Nil }(); $!p }
        method later { my &b = { $!p = Nil }; &b }
        method now { $!p }
        method gone { $!p = 3; undefine $!p; $!p }
        method described { $!p.VAR.default }
        method missing { @!l[3], %!h<a> }
        method assigned { @!l = 1, Nil; %!h = a => 1; |@!l, %!h<z> }
    }
    is (5 but Dflt).p, 7, 'Nil resets a private attribute to its default';
    is (5 but Dflt).block, 7, '... in a block';
    is (5 but Dflt).gone, 7, 'undefine does too';
    is (5 but Dflt).described, 7, '.VAR.default';
    my $o = 5 but Dflt;
    $o.later.();
    is $o.now, 7, '... in a block that outlives the method';
    $o.q = Nil;
    is $o.q, 8, 'Nil through the accessor';
    is-deeply $o.missing, (9, 10), 'elements an array or a hash lacks';
    is-deeply $o.assigned, (1, 9, 10), '... after an assignment';
    role Elems { has @.e is rw is default(4) }
    my $e = 5 but Elems;
    $e.e = 1, 2;
    is $e.e[5], 4, '... after one through the accessor';
}
{
    role Typed { has Int $!t is default(7) = 1; has Int $!u = 1; method g { $!t = Nil; $!u = Nil; $!t, $!u } }
    is-deeply (5 but Typed).g, (7, Int), 'a typed attribute with and without a default';
}

# --- one name in two classes
{
    class With { has $!n is default(9) = 1; has @!l is default(9);
        method n { $!n = Nil; $!n }
        method l { @!l = 1, Nil; @!l.List }
        method later { my &b = { $!n = Nil }; &b }
        method now { $!n } }
    class Without { has $!n = 1; has @!l;
        method n { $!n = Nil; $!n }
        method l { @!l = 1, Nil; @!l.List } }
    class Another { has $!n is default(3) = 1; method run(&code) { code() } }
    role Mixed { has $!n = 1; method n { $!n = Nil; $!n } }
    is With.new.n, 9, 'a class whose attribute has a default';
    is-deeply Without.new.n, Any, '... gives it to no other class';
    is-deeply (5 but Mixed).n, Any, '... and to no role';
    is With.new.n, 9, '... and keeps it';
    is-deeply With.new.l, (1, 9), 'elements of an array attribute';
    is-deeply Without.new.l, (1, Any), '... of another class';
    my $w = With.new;
    Another.new.run($w.later);
    is $w.now, 9, 'a block called by a method of a class with another default';
}
{
    class Base { has $.w is rw is default(7) = 1 }
    class Derived is Base { method y { $.w = Nil; $.w } }
    my $o = Derived.new;
    $o.w = Nil;
    is $o.w, 7, 'the default of an inherited attribute, through the accessor';
    is Derived.new.y, 7, '... and through $.w';
}

# --- is required
{
    role Req { has $!r is required; has $.other = 3 }
    role Why { has $.r is required('of this') }
    role Built { has $!r is required; submethod BUILD { $!r = 4 }; method g { $!r } }
    class Plain { }
    for 5, 'a', [1], Plain.new -> $value {
        throws-like { $value but Req }, X::Attribute::Required, :name<$!r>, :why(1),
            "a role with a required attribute mixed into a {$value.^name}";
    }
    throws-like { 5 but Why }, X::Attribute::Required, :why('of this'), 'the reason';
    is (5 but Why(3)).r, 3, 'a value for it';
    is (5 but Built).g, 4, 'BUILD sets it';
    is (Int but Req).^name, 'Int+{Req}', 'a type object needs none';
    my $ran = 0;
    role First { has $.a = $ran++; has $.r is required }
    try 5 but First;
    is $ran, 0, 'asked before the first default runs';
}

# --- .clone of a List
{
    role Copied { has $.w is rw = 1 }
    my $list = (1, 2) but Copied;
    my $copy = $list.clone;
    $copy.w = 5;
    is-deeply ($list.w, $copy.w), (1, 5), 'the copy of a List has its own attributes';
    is $list.clone(w => 6).w, 6, '... which .clone may set';
    is $list.w, 1, '... leaving the original';
    is $copy.join(' '), '1 2', 'the elements';
}

# --- a type object
{
    my $ran = 0;
    role Attr {
        has $!p = $ran++;
        has $.q is rw = 1;
        has @!l;
        method read { $!p }
        method text { "a$!p" }
        method write { $!p = 2 }
        method add { $!p++ }
        method bind { $!p := 2 }
        method array { @!l.push(1) }
        method block { { $!p }() }
        method guarded { self.defined ?? $!p.defined !! 'type' }
    }
    my \T = Int but Attr;
    is $ran, 0, 'no default runs for a type object';
    for <read text write add array block> -> $m {
        throws-like { T."$m"() }, Exception,
            message => /'Cannot look up attributes in a Int+{Attr} mixin type object'/,
            "a private attribute: .$m";
    }
    throws-like { T.bind }, Exception,
        message => /'Cannot bind attributes in a Int+{Attr} mixin type object'/, '... bound';
    throws-like { T.q }, X::Parameter::InvalidConcreteness,
        message => /'Invocant of method \'q\' must be an object instance'/, 'an accessor';
    throws-like { T.q = 3 }, X::Parameter::InvalidConcreteness, '... assigned to';
    is T.guarded, 'type', 'a method that asks first';
    is (5 but Attr).guarded, True, '... of a value';
}
