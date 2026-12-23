use Test;

# What rakudo says of a non-ASCII symbol or number right after a term, where a
# word is "Two terms in a row" (#23084).

plan 9;

sub message(Str $code) { (try EVAL $code) // $!.message }

for '1Ⅳ', '$x∞', 'my $y = 1Ⅳ', '[1Ⅳ]', '"a"“b”' -> $term {
    like message("my \$x = 3; $term"), /'Bogus postfix'/, "$term is a bogus postfix";
}
unlike message('my $x = 3; $x ∞'), /'Two terms' | 'Bogus'/, 'after a space it is neither';
like message('my $x = 3; $x é'), /'Two terms in a row'/, 'a letter is a second term';
like message('my $x = 3; $x 5'), /'Two terms in a row'/, 'an ASCII number too';
is EVAL('my $x = 3; $x½'), 3.5, 'a vulgar fraction is a postfix';
