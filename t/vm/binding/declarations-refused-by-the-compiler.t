use Test;

# Declarations rakudo refuses while it compiles, and where the errors point
# (#24339).

plan 36;

# $code does not run: compiling it dies with $message, pointing behind $pre.
# (`.pre` holds the last 40 characters of what is ahead of the place.)
sub refused(Str $code, Str $message, Str $pre?) {
    my $*RAN = False;
    my $error;
    {
        EVAL '$*RAN = True; ' ~ $code;
        CATCH { default { $error = $_ } }
    }
    nok $*RAN, "nothing of it ran: $code";
    is $error.message.lines.join(' '), $message, 'the message';
    is $error.pre, ('$*RAN = True; ' ~ $pre).substr(*-($error.pre.chars)), 'the place' with $pre;
}

# A literal of a sub or a method with a signature takes no placeholder.
sub overrides($name) { "Placeholder variable '$name' cannot override existing signature" }
refused 'my $x = sub ($b) { $^a }', overrides('$^a'), 'my $x = sub ($b) { ';
refused 'my $x = sub () { $^a }', overrides('$^a'), 'my $x = sub () { ';
refused 'my $x = sub ($b) { @_ }', overrides('@_'), 'my $x = sub ($b) { ';
refused 'if 0 { my $x = sub ($b) { $^a } }', overrides('$^a'), 'if 0 { my $x = sub ($b) { ';

is EVAL('my $x = sub ($b) { $b.map({ $^a + 1 }).join(",") }; $x([1, 2])'), '2,3',
    'a block in it takes its own';
is EVAL('my $x = sub { $^a + $:b }; $x(1, b => 2)'), 3, 'a sub without a signature takes them';
is EVAL('my $x = method { %_<a> }; $x(1, a => 7)'), 7, 'a method has a %_';
is EVAL('sub f { @_; my $x = sub ($b) { @_ }; $x(1) }; f(4).join'), '4',
    'the @_ of the sub around is a variable';

# In a method without a signature the error points at the placeholder.
refused 'class D { method m { for 1 { $^a } }; method n { $^a } }',
    'Placeholder variables (eg. $^a) cannot be used in a method. '
        ~ 'Please specify an explicit signature, like method n ($a) { ... }',
    'class D { method m { for 1 { $^a } }; method n { ';

# The value of a computed `is default` is checked by the compiler.
refused 'class A { has int $.a is default(3+0) }',
    q[Can never assign default value Int (3) to attribute '$!a', it expects: int],
    'class A { has int ';
refused 'class B { has Int $.a is default("a" ~ "b") }',
    q[Can never assign default value Str ("ab") to attribute '$!a', it expects: Int],
    'class B { has Int ';
is EVAL('class C { has Int $.a is default(3+0) }; C.new.a'), 3, 'a fitting one is the value';
refused 'my Int $x is default("a" ~ "b")',
    q[Default value 'ab' will never bind to a variable of type Int],
    'my Int ';

# A variable no code can name is still declared once.
sub again($symbol) { "Redeclaration of symbol '$symbol'." }
refused 'my (@!, $b); my (@!, $c)', again('@!'), 'my (@!, $b); my (@!';
refused 'my ($a, &!); my ($b, &!)', again('&!'), 'my ($a, &!); my ($b, &!';
lives-ok { EVAL 'my (@!, $a); { my (@!, $b) }' }, 'in a block of its own it is another one';
