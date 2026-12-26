use Test;

# A mistake in what a string interpolates is the compile error of the program,
# whatever the quoting form.

plan 14;

sub refused(Str $code, Exception $type, Regex $message, Str $what) {
    my $error;
    {
        EVAL $code;
        CATCH { default { $error = $_ } }
    }
    ok $error ~~ $type && $error.message ~~ $message, $what
        or diag $error.^name ~ ": " ~ ($error.?message // "no error");
}

my $unclosed = /"quote-words subscript; couldn't find '>'"/;
refused 'my $x = 1; "a$x<y"', X::Comp, $unclosed, 'a variable and <';
refused 'my $x = 1; "a$x<"', X::Comp, $unclosed, 'the same at the end';
refused 'my @x = 1; "a@x<y"', X::Comp, $unclosed, 'an array and <';
refused '"100%x<y"', X::Comp, $unclosed, 'a hash and <';
refused 'my $x = 1; "a$x[0]<y"', X::Comp, $unclosed, 'after another subscript';
refused 'my $x = 1; "a$x.succ()<y"', X::Comp, $unclosed, 'after a method call';
refused 'my $x = 1; qq{$x<y}', X::Comp, $unclosed, 'in qq{ }';
refused 'my $x = 1; $_ = "a"; s/a/$x<y/', X::Comp, $unclosed, 'in a replacement';
refused "my \$x = 1; qq:to/E/;\n  a \$x<y\n  E\n", X::Comp, $unclosed, 'in a heredoc';

refused 'my $x = 1; $_ = "a"; s/a/$x[1 2]/', X::Syntax::Confused, /'Two terms in a row'/,
    'two terms in a subscript of a replacement';
refused "my \$x = 1; qq:to/E/;\n  a \$x[1 2]\n  E\n", X::Syntax::Confused, /'Two terms in a row'/,
    'two terms in a subscript of a heredoc';
refused '$_ = "a"; s/a/{1 2}/', X::Syntax::Confused, /'Two terms in a row'/,
    'two terms in the block of a replacement';

my %x = y => 3;
is "a%x<y>", "a3", 'a closed subscript';
my $x = 1;
is "a $x < 3", "a 1 < 3", 'a blank before the <';
