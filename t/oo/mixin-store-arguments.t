use Test;

# A role mixed into an `@`/`%` gets the assignment's right-hand side as it
# is, and the declaration's initializer as `STORE(..., :INITIALIZE)` (#21609).

plan 12;

my @log;
my role C {
    method STORE(|a) is raw {
        @log.push: a.raku;
        self.^mixin_base.^find_method('STORE')(self, |a)
    }
}

my @a; @a does C;
@a = 3;       is @log.pop, '\(3)', 'a single value is passed as it is';
is @a.raku, '[3]', '... and stored';
@a = 1, 2;    is @log.pop, '\((1, 2))', 'a list is one List argument';
my @b = 5, 6;
@a = @b;      is @log.pop, '\([5, 6])', 'an Array is passed as the Array';
my $x = [1, 2];
@a = $x;      is @log.pop, '\($[1, 2])', 'an itemized Array stays itemized';
is @a.raku, '[[1, 2],]', '... and is one element';
@a = 1..3;    is @log.pop, '\(1..3)', 'a Range is passed as the Range';

my %h; %h does C;
%h = a => 1;  is @log.pop, '\("a" => 1)', 'a single Pair to a Hash';
is %h.raku, '{:a(1)}', '... and stored';

my @u does C = 9, 10;
is @log.pop, '\((9, 10), :INITIALIZE)', 'a does-declaration initializes';

multi trait_mod:<is>(Variable:D $v, :$logged!) { $v.var.VAR.^mixin: C }
my @t is logged = 8;
is @log.pop, '\(8, :INITIALIZE)', 'a trait-declared @ initializes';
my %t is logged = b => 2;
is @log.pop, '\("b" => 2, :INITIALIZE)', 'a trait-declared % initializes';
