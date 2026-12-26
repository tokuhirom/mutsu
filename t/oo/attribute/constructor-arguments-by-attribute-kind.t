use Test;

# What `.new`, `.bless` and `.clone` take for an attribute, by its sigil and
# traits. The expected values are rakudo's.

plan 43;

# A hash attribute takes what a hash variable takes.
class WithHash {
    has %.a is rw;
}
class Plain { }
for Int, Any, Plain, Plain.new, v1 -> \value {
    throws-like { WithHash.new(a => value) }, X::Hash::Store::OddNumber, ".new, {value.raku}";
    throws-like { WithHash.bless(a => value) }, X::Hash::Store::OddNumber, ".bless, {value.raku}";
    throws-like { WithHash.new.clone(a => value) }, X::Hash::Store::OddNumber, ".clone, {value.raku}";
    throws-like { WithHash.new.a = value }, X::Hash::Store::OddNumber, "accessor, {value.raku}";
    throws-like { my %h = value }, X::Hash::Store::OddNumber, "variable, {value.raku}";
}
for { $_ }, * + 1, /x/ -> $code {
    throws-like { WithHash.new(a => $code) }, Exception, message => /^'Cannot use a Callable'/,
        ".new, {$code.^name}";
}
class TypedHash { has Int %.a }
throws-like { TypedHash.new(a => { $_ }) }, Exception, message => /'store in a Hash[Int].'/,
    'the message names the typed hash';
class Listed { method list { (a => 1, b => 2) } }
is-deeply WithHash.new(a => Listed.new).a, { a => 1, b => 2 }, 'an object with a `list` gives its pairs';

# A code attribute takes code.
class WithCode { has &.a }
throws-like { WithCode.new(a => 3) }, X::TypeCheck::Assignment, '&.a refuses a number';
throws-like { WithCode.bless(a => Int) }, X::TypeCheck::Assignment, '&.a refuses a type object';
is-deeply WithCode.new(a => Nil).a, Callable, 'Nil resets &.a';

# `is required`.
class Need { has @.a is required }
throws-like { Need.new }, X::Attribute::Required, '@.a is required, .new';
throws-like { Need.bless }, X::Attribute::Required, '@.a is required, .bless';
class NeedBuild { has @.a is required; submethod BUILD(:$z) { @!a = 1 if $z } }
throws-like { NeedBuild.new }, X::Attribute::Required, 'a BUILD that sets nothing, .new';
throws-like { NeedBuild.bless }, X::Attribute::Required, 'a BUILD that sets nothing, .bless';
is-deeply NeedBuild.bless(:z).a, [1], 'a BUILD that sets it';
class NeedScalar { has $.a is required; submethod BUILD(:$z) { $!a = $z } }
lives-ok { NeedScalar.bless }, 'a BUILD that assigns an undefined value counts';
{
    my class Redeclared { has $.a is required }
    throws-like { Redeclared.new(3) }, X::Constructor::Positional,
        message => "Default constructor for 'Redeclared' only takes named arguments",
        'a positional argument is refused first';
}

# `.clone` goes by the accessors, and checks what it stores.
class Private { has $!a is built; method get { $!a } }
is Private.new(a => 1).clone(a => 7).get, 1, '.clone leaves a private attribute alone';
class TypedArray { has Int @.a }
is-deeply TypedArray.new.clone(a => 7).a, Array[Int].new(7), '.clone keeps the element type';

# A type object is checked by the `where` clause.
class Where { has $.a where { .defined } = 5 }
throws-like { Where.new(a => Int) }, X::TypeCheck::Assignment, 'an undefined value and `where`';
