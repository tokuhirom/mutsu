use Test;

# `:=` to an attribute that declares an element type (`has Int @.a`) asks for a
# container of that type, as a bind to a variable does.

plan 8;

subtest 'an array attribute takes an array of its element type only' => {
    my class C { has Int @.a = 1, 2; method m(\v) { @!a := v } }
    my $o = C.new;
    throws-like { $o.m([8]) }, X::TypeCheck::Binding, 'an untyped array';
    throws-like { $o.m((1, 2)) }, X::TypeCheck::Binding, 'a List';
    throws-like { $o.m(my Str @) }, X::TypeCheck::Binding, 'an array of another type';
    is-deeply $o.a, Array[Int].new(1, 2), 'a refused bind changes nothing';
    my Int @i = 3, 4;
    $o.m(@i);
    @i.push: 5;
    is-deeply $o.a, Array[Int].new(3, 4, 5), 'the attribute is the bound array';
}

subtest 'the bound array keeps its own type' => {
    my class C { has Cool @.a; method m(\v) { @!a := v } }
    my $o = C.new;
    $o.m(my Int @ = 1, 2);
    is $o.a.^name, 'Array[Int]', 'an Array[Int] bound to a Cool attribute';
}

subtest 'Mu and Any are declared types too' => {
    my class C { has Mu @.a; has Any @.b; has @.c;
        method bind-a(\v) { @!a := v }; method bind-b(\v) { @!b := v }; method bind-c(\v) { @!c := v } }
    my $o = C.new;
    throws-like { $o.bind-a([1]) }, X::TypeCheck::Binding, 'Mu';
    throws-like { $o.bind-b([1]) }, X::TypeCheck::Binding, 'Any';
    lives-ok { $o.bind-c([1]) }, 'an attribute without a type takes any array';
}

subtest 'hash attributes' => {
    my class C { has Int %.a; method m(\v) { %!a := v } }
    my $o = C.new;
    throws-like { $o.m({ a => 1 }) }, X::TypeCheck::Binding, 'an untyped hash';
    my Int %i = a => 2;
    $o.m(%i);
    %i<b> = 3;
    is-deeply $o.a.sort.map(*.value).List, (2, 3), 'the attribute is the bound hash';
}

subtest 'hash attributes with a key type' => {
    my class C { has Int %.a{Str}; method m(%v) { %!a := %v } }
    my $o = C.new;
    my Int %i{Str} = a => 1;
    $o.m(%i);
    %i<b> = 2;
    is $o.a.elems, 2, 'the attribute is the bound hash';
    throws-like { $o.m(my Str %{Str}) }, X::TypeCheck::Binding, 'another value type';
    throws-like { $o.m({ a => 1 }) }, X::TypeCheck::Binding, 'an untyped hash';
}

subtest 'objects that do the role' => {
    my class P does Positional[Int] { method AT-POS($i) { $i } }
    my class Q does Positional { method AT-POS($i) { $i } }
    my class C { has Int @.a; method m(\v) { @!a := v } }
    my $o = C.new;
    $o.m(P.new);
    is $o.a[3], 3, 'Positional[Int]';
    throws-like { $o.m(Q.new) }, X::TypeCheck::Binding, 'Positional without a type';
}

subtest 'in BUILD' => {
    my class C { has Int @.a; submethod BUILD(:@a) { @!a := @a } }
    is-deeply C.new(a => Array[Int].new(1)).a, Array[Int].new(1), 'a typed array';
    throws-like { C.new(a => [1, 2]) }, X::TypeCheck::Binding, 'an untyped one';
}

subtest 'a typed array behind a sigilless parameter' => {
    my class C { has $.a; has Array[Int] $.b; has Hash[Int] $.c;
        method bind-a(\v) { $!a := v }; method bind-b(\v) { $!b := v }; method bind-c(\v) { $!c := v } }
    my $o = C.new;
    my Int @i = 4,;
    my Int %h = a => 4;
    lives-ok { $o.bind-a(@i) }, 'bound to an untyped scalar attribute';
    lives-ok { $o.bind-b(@i) }, 'bound to an Array[Int] attribute';
    lives-ok { $o.bind-c(%h) }, 'bound to a Hash[Int] attribute';
    @i.push: 5;
    is-deeply ($o.a.elems, $o.b.elems, $o.c<a>), (2, 2, 4), 'the attributes are the bound containers';
}
