use Test;

# An error names a value's type with the roles mixed into it (#24406).

role R { }
sub message(&code) { try code(); $!.message }

sub with-role { 1 }
&with-role does R;
sub pure-one is pure { 1 }
my $int = 5 but R;

subtest 'No such method' => {
    is message({ $int.foo }),
        "No such method 'foo' for invocant of type 'Int+\{R}'", 'a value with a role';
    is message({ (Int but R).foo }),
        "No such method 'foo' for invocant of type 'Int+\{R}'", 'a type object with a role';
    is message({ &with-role.foo }),
        "No such method 'foo' for invocant of type 'Sub+\{R}'", 'a sub with a role';
    is message({ &pure-one.foo }),
        "No such method 'foo' for invocant of type 'Sub+\{is-pure}'", 'a pure sub';
    is message({ ("ab" but R).foo }), "No such method 'foo' for string 'ab'",
        'a string is named by its text';
    is message({ <42>.foo }), "No such method 'foo' for string '42'", 'so is an allomorph';
    try $int.foo;
    is $!.typename, 'Int+{R}', '.typename';
    is $!.method, 'foo', '.method';
    is $int.?foo // 'none', 'none', '.? answers Nil';
}

subtest 'the error of another call in the method is left alone' => {
    class Inner { method go { 5.foo } }
    my $o = Inner.new but R;
    is message({ $o.go }), "No such method 'foo' for invocant of type 'Int'", 'its own type';
}

subtest 'type checks' => {
    is message({ my Str $x = $int }),
        'Type check failed in assignment to $x; expected Str but got Int+{R} (5)', 'assignment';
    is message({ my Str $x := $int }),
        'Type check failed in binding; expected Str but got Int+{R} (5)', 'binding';
    is message({ my Int $x = &pure-one }).contains('got Sub+{is-pure} ('), True, 'a pure sub';
    is message({ my Int $x = &with-role }).contains('got Sub+{R} ('), True, 'a sub with a role';
    is message({ my Str $x = (1, 2) }),
        'Type check failed in assignment to $x; expected Str but got List ((1, 2))', 'a List';
}

subtest 'a binding names what the variable holds' => {
    my class A { }
    my $a = A.new;
    is message({ my Str $x := $a }),
        'Type check failed in binding; expected Str but got A (A.new)', 'an object';
    my $list = [1, 2];
    is message({ my Str $x := $list }),
        'Type check failed in binding; expected Str but got Array ([1, 2])', 'an array';
    my Int $undefined;
    is message({ my Str $x := $undefined }),
        'Type check failed in binding; expected Str but got Int (Int)', 'a type object';
}

subtest 'type names of routines' => {
    is &pure-one.^name, 'Sub+{is-pure}', '.^name of a pure sub';
    is &with-role.^name, 'Sub+{R}', '.^name of a sub with a role';
    is &abs.^name, 'Sub+{is-pure}', 'a pure built-in';
    is &say.^name, 'Sub', 'a plain built-in';
}

subtest '.? on a value with roles mixed in' => {
    my role Asks { method ask { self.?no-such // 'nothing' } }
    my sub typed(--> Int) { 1 }
    &typed does Asks;
    is &typed.ask, 'nothing', 'a sub with a return type, inside a method of the role';
    is &typed.?no-such // 'nothing', 'nothing', 'the same sub, from outside';
    is &abs.?no-such // 'nothing', 'nothing', 'a pure built-in';
    is (5 but Asks).ask, 'nothing', 'an integer';
    my role Misses { method miss { (6 but Asks).no-such } }
    dies-ok { (5 but Misses).?miss }, 'a miss on another value inside the method still dies';
}

done-testing;
