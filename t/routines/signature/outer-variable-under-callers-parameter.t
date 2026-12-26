use Test;

# A sub that reads or changes a variable of a scope around it means that
# variable, whatever the routine that called it names its parameters (#24036).
# `callframe` and a `my class` give the calling routine a full call frame.

plan 19;

sub to-w($z is rw) { $z = 'w' }

{
    sub subst-in() { my $x = 'ab'; my sub g { $x ~~ s/a/c/ }; my sub h($x) { my class Q {}; g }; h(5); $x }
    is subst-in(), 'cb', 's/// on the outer variable';
    sub trans-in() { my $x = 'ab'; my sub g { $x ~~ tr/a/c/ }; my sub h($x) { callframe; g }; h(5); $x }
    is trans-in(), 'cb', 'tr/// on the outer variable';
    sub rw-in() { my $x = 1; my sub g { to-w($x) }; my sub h($x) { callframe; g }; h(3); $x }
    is rw-in(), 'w', 'the outer variable as an `is rw` argument';
    sub bind-in() { my $x = 1; my sub g { my $r := $x; $r = 5 }; my sub h($x) { callframe; g }; h(3); $x }
    is bind-in(), 5, 'another name bound to the outer variable';
    sub step-in() { my $x = 1; my sub g { $x++; $x += 2 }; my sub h($x) { callframe; g }; h(3); $x }
    is step-in(), 4, '++ and += on the outer variable';
}

my $file = 1;
sub file-rw { to-w($file) }
sub file-bind { my $r := $file; $r = 5 }
sub direct-rw($file) { callframe; file-rw() }
sub direct-bind($file) { callframe; file-bind() }
direct-rw(7);
is $file, 'w', 'a file variable as an `is rw` argument';
direct-bind(7);
is $file, 5, 'another name bound to a file variable';

{
    sub param-rw($x) { my sub g { to-w($x) }; g; $x }
    dies-ok { param-rw(1) }, 'a read-only parameter around the sub is still refused';
    sub param-bind($x) { my sub g { my $r := $x; $r = 4 }; g; $x }
    dies-ok { param-bind(1) }, 'also through another name';
    sub param-subst($x) { my sub g { $x ~~ s/a/b/ }; g; $x }
    dies-ok { param-subst('a') }, 'also by s///';
    my $five := 5;
    sub bound-subst { $five ~~ s/5/6/ }
    dies-ok { bound-subst() }, 'and a variable bound to a value';
}

module Typed {
    my Int $q = 3;
    sub set($v) { callframe; $q = $v; $q }
    {
        my Str $q = 'a';
        is set(4), 4, 'a store to a variable of the package body';
        is $q, 'a', 'leaves the variable of the calling block alone';
    }
    is $q, 4, 'and is of the type of the variable it means';
}

sub in-routine {
    package Nested {
        my $l = 1;
        {
            my $l = 5;
            our sub post { $l++; $l }
            our sub pre { ++$l }
            our sub add { $l += 1; $l }
            our sub get { $l }
        }
    }
    is Nested::post(), 6, '++ in an `our sub` of a package in a routine';
    is Nested::pre(), 7, 'the prefix form';
    is Nested::add(), 8, '+=';
    is Nested::get(), 8, 'another sub of the block sees them';
}
in-routine();

{
    my $x = 1;
    my &c = { to-w($x) };
    sub run($x, &c) { callframe; c() }
    run(3, &c);
    is $x, 'w', 'a closure hands on the variable it closes over';
}
