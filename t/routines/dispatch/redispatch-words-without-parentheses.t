use v6;
use Test;

# The redispatch routines written as bare words, and where nothing dispatches.

plan 18;

{
    multi f() { 1 }
    multi f($a) { my $x = samewith; $x + 1 }
    is f(3), 2, 'samewith without parentheses calls the routine again';
}
{
    multi f() { 1 }
    multi f($a) { samewith }
    is f(3), 1, 'as the last statement';
}
{
    multi f() { 1 }
    multi f($a) { (samewith, 2) }
    is f(3).join(' '), '1 2', 'in a list';
}
{
    my class A {
        multi method m { 3 }
        multi method m($a) { samewith }
    }
    is A.m(1), 3, 'in a method, which keeps its invocant';
}
{
    my @seen;
    sub count { @seen.push(1); @seen < 3 ?? (samewith) !! 'done' }
    is count(), 'done', 'in an only sub';
    is @seen.elems, 3, 'which ran three times';
}
{
    my sub samewith { 7 }
    is samewith, 7, 'a sub of the name comes first';
}
{
    my \samewith = 8;
    is samewith, 8, 'and so does a term';
}
# (Not in a block that `throws-like` calls: `throws-like` is a dispatcher itself.)
try samewith;
like $!.message, /'outside of a routine'/, 'samewith in no routine';

sub no-callee { nextcallee }
sub no-last { lastcall }
try no-callee;
isa-ok $!, X::NoDispatcher, 'nextcallee in a plain sub';
try no-last;
isa-ok $!, X::NoDispatcher, 'lastcall in a plain sub';
{
    multi f { nextcallee }
    is-deeply f(), Nil, 'nextcallee in the last candidate';
}
{
    my class A { method m { nextcallee }; method l { lastcall } }
    is-deeply A.m, Nil, 'nextcallee in a method that overrides nothing';
    is A.l, True, 'lastcall there';
    my class B { has $.x; submethod BUILD { $!x = nextcallee.raku ~ lastcall } }
    is B.new.x, 'NilTrue', 'both in a BUILD';
}

# The format is not optional.
throws-like { sprintf(|()) }, Exception, 'sprintf without a format', message => /'Too few positionals'/;
throws-like { my @a; printf(|@a) }, Exception, 'printf without a format', message => /'Too few positionals'/;
is sprintf(''), '', 'an empty format';
