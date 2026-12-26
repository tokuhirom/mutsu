use Test;

# The default of a native attribute, the type of an element of a declaring
# signature, and a constant with no initializer (#24339).

plan 30;

# A constant as the default of a `str` attribute is stored as its string.
class Text {
    has str $.int = 1;
    has str $.rat = 1.5;
    has str $.num = 1e0;
    has str $.bool = True;
    has str $.version = v1.2;
    has str $.str = "x";
}
is Text.new.int, "1", 'an Int';
isa-ok Text.new.int, Str, 'it is a string';
is Text.new.rat, "1.5", 'a Rat';
is Text.new.num, "1", 'a Num';
is Text.new.bool, "True", 'a Bool';
is Text.new.version, "1.2", 'a Version';
is Text.new.str, "x", 'a string';
is Text.new(int => "q").int, "q", 'an argument replaces the default';

role Named { has str $.a = 1 }
class Does does Named { }
is Does.new.a, "1", 'an attribute of a role';

# The exception of `code`, compiled.
sub refused(Str $code) {
    try EVAL $code;
    my $error = $!;
    $error ~~ X::Comp::Group ?? $error.panic // $error.sorrows[0] !! $error
}

sub points(Str $code, Str $message, Str $pre) {
    my $error = refused($code);
    is $error.message, $message, "message of: $code";
    ok $error.pre.ends-with($pre), "place of: $code";
}

my $int = 'This type cannot unbox to a native integer: P6opaque, Str';
my $num = 'This type cannot unbox to a native number: P6opaque, Str';
points 'class A { has int $.a = "x" }', $int, 'class ';
points 'class B { has uint $!a = "x" }', $int, 'class ';
points 'class C { has num $.a = "x" }', $num, 'class ';
points 'role R { has int $.a = "x" }; class D does R { }', $int, '; class ';
ok refused('class E { has int $.a = "x" }') ~~ X::Comp, 'it is a compile-time error';

lives-ok { EVAL 'role S { has int $.a = "x" }' }, 'a role alone may declare it';
lives-ok { EVAL 'class F { has int $.a = Str; has str $.b = Any }' },
    'a type object is accepted by the declaration';
throws-like 'class G { has Str $.a = 1 }', X::TypeCheck::Attribute::Default,
    'an attribute that is not native';

my $invalid = q[Invalid typename 'Foo' in parameter declaration.];
points 'my ($a, Foo $x)', $invalid, '($a,';
points 'my (Foo $x, $a) = 1, 2', $invalid, 'my (';
like (try { EVAL 'my Foo ($a, $b)' } // $!.gist), /"Type 'Foo' is not declared"/,
    'a type ahead of the parentheses';

my $missing = 'Missing initializer on constant declaration';
is refused('constant $x ;').pre, 'constant $x', 'a constant with no initializer';
is refused('constant Foo   $x = 1').pre, 'constant Foo', 'a type ahead of the name';
is refused('constant Foo is export;').pre, 'constant Foo is export', 'behind the trait';
is refused('constant $x ;').message, $missing, 'the message';
