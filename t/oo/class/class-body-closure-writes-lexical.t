use Test;

# A closure or a sub in a class body writes the body's own `my` variable, which
# the statements after it, and the methods, then see (ADR-23781).

plan 10;

my %got;

class Assign {
    my $v = 1;
    my &w = { $v = 2 };
    w();
    %got<assign> = $v;
    method v { $v }
}
is %got<assign>, 2, 'an assignment in a closure';
is Assign.v, 2, 'a method sees it';

class Compound {
    my $v = 1;
    my &w = { $v += 4 };
    w(); w();
    %got<compound> = $v;
}
is %got<compound>, 9, 'a compound assignment, twice';

class Routine {
    my $v = 1;
    sub w { $v = 2 }
    w();
    %got<sub> = $v;
}
is %got<sub>, 2, 'an assignment in a named sub';

class Undefined {
    my $v;
    my &w = sub { $v = 'set' };
    w();
    %got<undefined> = $v;
}
is %got<undefined>, 'set', 'a variable declared without a value';

class Shared {
    my $v = 0;
    my &up = { $v = $v + 1 };
    my &get = { $v };
    up(); up();
    %got<shared> = get();
    $v = 10;
    up();
    %got<both> = get();
    method up { up(); $v }
}
is %got<shared>, 2, 'two closures share the variable';
is %got<both>, 11, 'and the body itself writes the same one';
is Shared.up, 12, 'so does a closure called from a method';

class Outer {
    my $v = 'outer';
    class Inner {
        my $v = 'inner';
        my &w = { $v = 'changed' };
        w();
        %got<inner> = $v;
    }
    %got<outer> = $v;
}
is %got<inner>, 'changed', 'a nested class writes its own variable';
is %got<outer>, 'outer', 'not the one around it';
