use v6;
use Test;

# A hyper operator or coercion answers values, which a writable loop parameter
# refuses, but for the Array it makes of an Array (#23183).

plan 10;

my $u = 1;
throws-like { for ($u, 2)>>.Int -> $a is rw { } }, X::Parameter::RW, 'a hyper coercion of a List';
throws-like { for ($u,)>>.Int <-> $a { $a = 5 } }, X::Parameter::RW, 'with <->';
throws-like { for (1, 2) >>+>> 1 -> $a is rw { } }, X::Parameter::RW, 'a hyper operator';
is $u, 1, 'the variable keeps its value';

my @a = 1, 2;
lives-ok { for @a>>.Int -> $c is rw { $c = 3 } }, 'the Array of an Array has containers';
is-deeply @a, [1, 2], 'and they are its own';

my class A { has $.a is rw = 1 }
my @o = A.new, A.new;
lives-ok { for @o.List>>.a -> $c is rw { $c = 4 } }, 'an accessor hands out its container';

is-deeply (gather for (1, 2)>>.succ -> $c is copy { take $c++ }).List, (2, 3), 'is copy';

# A warning about an undefined operand names the line of its own statement.
my $proc = run $*EXECUTABLE, '-e', "my \$x;\nmy \$s = 0;\n\$s = \$x + 1;\n", :err;
my $err = $proc.err.slurp(:close);
like $err, /'$x of type Any in numeric context'/, 'the warning names the variable';
like $err, /'line 3'/, 'and the line';
