use v6;
use Test;

plan 15;

# Issue #23325: an attribute's initializer is an assignment, so its value has
# to match the attribute's type, whoever evaluates it: the constructor before
# or after a BUILD, or bless.

my $str = "a";
my $int = 7;

sub refused(&code, $symbol, $what) {
    throws-like &code, X::TypeCheck::Assignment, $what, symbol => $symbol;
}

{
    class AfterBuild { has Int $.f = $str; submethod BUILD { } }
    refused { AfterBuild.new }, '$!f', 'in a class with a BUILD';
    class Blessed { has Int $.f = $str; method new { self.bless } }
    refused { Blessed.new }, '$!f', 'by bless';
    class CodeAfterBuild { has &.f = 5; submethod BUILD { } }
    refused { CodeAfterBuild.new }, '&!f', 'a & attribute in a class with a BUILD';
    class CodeBlessed { has &.f = 5; method new { self.bless } }
    refused { CodeBlessed.new }, '&!f', 'a & attribute by bless';
    class Parent { has Int $.f = $str }
    class Child is Parent { submethod BUILD { } }
    refused { Child.new }, '$!f', 'of a parent';
    role Typed[::T] { has T $.f = $str }
    class DoesIt does Typed[Int] { submethod BUILD { } }
    dies-ok { DoesIt.new }, 'of a parametric role';
    subset Even of Int where * %% 2;
    class Subset { has Even $.f = $int; submethod BUILD { } }
    refused { Subset.new }, '$!f', 'a subset';
}

# What matches is stored.
{
    class Good { has Int $.f = $int; submethod BUILD { } }
    is Good.new.f, 7, 'a matching value, after BUILD';
    class GoodBless { has Int $.f = $int; method new { self.bless } }
    is GoodBless.new.f, 7, 'a matching value, by bless';
    class Coerced { has Int() $.f = "5"; submethod BUILD { } }
    is-deeply Coerced.new.f, 5, 'a coercing type';
    class Native { has int $.f = $int; submethod BUILD { } }
    is Native.new.f, 7, 'a native type';
    class Reset { has Int $.f = Nil; submethod BUILD { } }
    is-deeply Reset.new.f, Int, 'Nil';
    class Assigned { has Int $.f = $str; submethod BUILD { $!f = 3 } }
    is Assigned.new.f, 3, 'an initializer that BUILD makes unnecessary is not run';
    is Blessed.bless(f => 4).f, 4, 'nor one that an argument replaces';
    class Code { has &.f = { 3 }; submethod BUILD { } }
    is Code.new.f.(), 3, 'a block';
}
