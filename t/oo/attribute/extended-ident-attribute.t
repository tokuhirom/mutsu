use Test;

# An attribute whose name is an extended identifier (`has $.b:<x>`,
# `my Str $.box:<│>`), and its accessor call `.b:<x>` (#20465).

plan 7;

class C {
    has $.b:<x> = 3;
    has $!p:<y> = 4;
    method public { $.b:<x> }
    method private { $!p:<y> }
}
is C.new.b:<x>, 3, 'the accessor of an extended-name attribute';
is C.new.public, 3, '$.b:<x> inside the class';
is C.new.private, 4, 'a private extended-name attribute';

class Output {
    my Str $.box:<│> = '│';
    my Str $.box:<└─> = '└─';
    method corner { $.box:<└─> }
}
is Output.box:<│>, '│', 'a class-level extended-name attribute';
is Output.corner, '└─', 'a second one, read inside the class';

my @a;
@a.push: <x y>;
is @a.elems, 1, 'a colon argument list after a method name is unchanged';
is C.new.b:<x>.succ, 4, 'a method chained on the extended accessor';
