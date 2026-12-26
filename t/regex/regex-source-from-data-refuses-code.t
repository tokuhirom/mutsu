use Test;

# A string that a regex takes as source does not run the code in it without
# `use MONKEY-SEE-NO-EVAL`, in every form that takes one.

plan 15;

no MONKEY-SEE-NO-EVAL; # `use Test` turns it on
my $ran = 0;
my $code = '{ $ran++ }';
my @code = $code, 'q';
my &refused = -> &match, $name {
    throws-like &match, X::SecurityPolicy::Eval, $name;
}
refused { "a6" ~~ / a <$code> / }, '<$x>';
refused { "a6" ~~ / a <@code> / }, '<@x>';
refused { "a6" ~~ / a <?@code> / }, '<?@x>';
refused { "a6" ~~ / a <!@code> / }, '<!@x>';
refused { "a6" ~~ / a <y=@code> / }, '<y=@x>';
refused { "a6" ~~ / a <y=$code> / }, '<y=$x>';
refused { "a6" ~~ / a <$( $code )> / }, '<$( code )>';
refused { "a6" ~~ / a <@( @code )> / }, '<@( code )>';
refused { "a6" ~~ / a <{ $code }> / }, '<{ code }>';
refused { "a6" ~~ / a <y={ $code }> / }, '<y={ code }>';
is $ran, 0, 'none of them ran';

my @plain = '\d', 'q';
my $plain = '\d';
is ("a6" ~~ / a <@plain> /).Str, 'a6', 'an array of plain sources matches';
is ("a6" ~~ / a <y=$plain> /)<y>.Str, '6', 'a plain source under an alias matches';
my @regex = / \d { $ran++ } /, 'q';
is ("a6" ~~ / a <@regex> /).Str, 'a6', 'a regex value matches';
is $ran, 1, '... and its code runs';
