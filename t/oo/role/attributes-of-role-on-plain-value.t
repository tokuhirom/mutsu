use Test;

# A role mixed into a value that is no object brings attributes that behave as
# an instance's do: stores check the declared type, atomic operations work on
# the attribute itself.

role Typed {
    has Int $!w = 1;
    has Int @!l;
    has Int %!h;
    has $!big where { !.defined || $_ > 0 } = 1;
    method scalar { $!w = 'q' }
    method op     { $!w ~= 'x' }
    method bind   { $!w := 'q' }
    method list   { ($!w, my $z) = 'q', 2 }
    method array  { @!l = 1, 'q' }
    method hash   { %!h = a => 'q' }
    method where  { $!big = -1 }
    method good   { $!w = 7; $!w += 1; $!w }
}
role Counter {
    has $!n = 1;
    has atomicint $!a = 1;
    method cas-code { cas $!n, { $_ + 1 }; $!n }
    method inc      { $!a⚛++; ⚛$!a }
    method set      { $!a ⚛= 9; $!a }
}
role Generic[::X] { has X $!w; method store($v) { $!w = $v } }

my @values = ('an Int' => { 5 }), ('a Str' => { 'abc' }), ('a List' => { (1, 2) }), ('an Array' => { [1, 2] }), ('a Hash' => { { a => 1 } }), ('a Range' => { (1..3) }), ('a routine' => { sub { 1 } });

for @values -> (:key($name), :value(&make)) {
    subtest $name => {
        plan 13;
        my $o = make() but Typed;
        for <scalar op list where> {
            throws-like { $o."$_"() }, X::TypeCheck::Assignment, "$_: the declared type is checked";
        }
        throws-like { $o.bind }, X::TypeCheck::Binding, 'bind: the declared type is checked';
        throws-like { $o.array }, X::TypeCheck, 'an element of an array attribute';
        throws-like { $o.hash }, X::TypeCheck, 'a value of a hash attribute';
        is $o.good, 8, 'a value of the type is stored';
        my $c = make() but Counter;
        is $c.cas-code, 2, '`cas` starts from the attribute';
        is $c.cas-code, 3, '... and keeps what it stored';
        is $c.inc, 2, '`⚛++` and `⚛` on the attribute';
        is $c.set, 9, '`⚛=` stores into the attribute';
        throws-like { (make() but Generic[Int]).store('q') }, X::TypeCheck::Assignment,
            'a type parameter as the declared type';
    }
}

# A role body with lexicals of its own has a scope per composition. The
# attributes are the role's in each of them.
role Scoped {
    my $calls = 0;
    has Int $!w = 1;
    has $.log is rw = '';
    has $!checked where { $_ > 0 } = 1;
    method inc       { $calls++; $!w++; $!log ~= 'i'; $!w }
    method bad       { $!w = 'q' }
    method !private  { $!w }
    method through   { $!w += 10; self!private }
}
for 5, 'abc', (1, 2), 6 -> $value {
    subtest "a role body with lexicals, mixed into $value.raku()" => {
        plan 6;
        my $o = $value but Scoped;
        is $o.inc, 2, 'a write to an attribute';
        is $o.inc, 3, '... is there at the next call';
        is $o.log, 'ii', '... and through the accessor';
        is $o.through, 13, '... and in a private method';
        throws-like { $o.bad }, X::TypeCheck::Assignment, 'the declared type is checked';
        is ($value but Scoped).inc, 2, 'another composition has its own attributes';
    }
}

done-testing;
