use Test;

# The error for an expression that stops in the middle, in every place that
# reads one: it names what is missing, not the bracket around it.

plan 33;

sub refused(Str $source, Str $message, Str $pre, Str $desc = $source) {
    subtest $desc => {
        plan 2;
        my $error;
        { EVAL $source; CATCH { default { $error = $_ } } }
        with $error {
            ok .message.contains($message), 'the message' or diag .message;
            is .?pre // '', $pre, 'the place';
        }
        else {
            flunk 'nothing was refused';
            flunk 'no place';
        }
    }
}

constant MISSING = 'Missing required term after infix';
constant TWO     = 'Two terms in a row';
constant STRANGE = 'Strange text after block';
constant COMMA   = 'found infix , instead';

# An infix without its right side.
refused '[1, 2 +]',              MISSING, '[1, 2 +';
refused '[1, 2, 3 ~]',           MISSING, '[1, 2, 3 ~';
refused '[1, 2; 3 ~]',           MISSING, '[1, 2; 3 ~';
refused '[1, 2 and]',            MISSING, '[1, 2 and';
refused '[1, 2 =>]',             MISSING, '[1, 2 =>';
refused '[1, 2 ~, 3]',           COMMA,   '[1, 2 ~,';
refused 'sub f($a = 1 +) { }',   MISSING, 'sub f($a = 1 +';
refused 'sub f($a = 1 *, $b) { }', COMMA, 'sub f($a = 1 *,';
refused '"$(1 +)"',              MISSING, '"$(1 +';
refused '"@(1 +)"',              MISSING, '"@(1 +';
refused '"%(1 +)"',              MISSING, '"%(1 +';
refused 'my @a; "@a[0 +]"',      MISSING, 'my @a; "@a[0 +';
refused 'my %h; "%h{1 +}"',      MISSING, 'my %h; "%h{1 +';
refused 'my $x; "$x.foo(1 +)"',  MISSING, 'my $x; "$x.foo(1 +';
refused 'sub f(|) { }; "&f(1 +)"', MISSING, 'sub f(|) { }; "&f(1 +';

# A second term.
refused '$(1 + 2 3)',            TWO,     '$(1 + 2';
refused '"$(1 + 2 3)"',          TWO,     '"$(1 + 2';
refused '"%(1 file)"',           TWO,     '"%(1';
refused '%(a => 1 2)<a>',        TWO,     '%(a => 1';
refused '@(1; 2 3)',             TWO,     '@(1; 2';
refused '$(say 1 if 1 3)',       TWO,     '$(say 1 if 1';
refused '"a{1 + 2"',             TWO,     '"a{1 + 2';

# A statement behind a block.
refused '$({ 1 } 3)',            STRANGE, '$({ 1 }';
refused '$(if 1 { 2 } 3)',       STRANGE, '$(if 1 { 2 }';
refused '$(class A { } 3)',      STRANGE, '$(class A { }';

# `$x ++` is the infix `+` and a prefix `+` without its operand.
refused 'my $x = 5; $x ++',      'Prefix + requires an argument', 'my $x = 5; $x ++';
refused 'my $x = 5; $x --',      'Prefix - requires an argument', 'my $x = 5; $x --';

# What is still read.
is $(1; #`(c) 3), 3, 'a comment behind a semicolon';
is $(if 1 { 2 }
     3), 3, 'a new line behind a block';
is $(my $y = 1; $y + 1), 2, 'two statements';
is "@($y, 2)[1] and $($y + 1)", '2 and 2', 'contextualizers in a string';
is "%(a => 1)<a>", '1', 'a hash contextualizer in a string';
is [1, 2 + 3,].raku, '[1, 5]', 'a trailing comma';
