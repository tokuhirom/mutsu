use Test;

# https://github.com/tokuhirom/mutsu/issues/24015
# A malformed `\c`, `\x` or `\o` is a compile-time error in every quoting
# construct and in a regex; only the wording differs between the two.

sub refused(Str $code, $type, Str $message) {
    subtest $code => {
        plan 2;
        try EVAL $code;
        isa-ok $!, $type;
        is $!.?message, $message;
    }
}

my $character := 'Unrecognized \c character';

# In a quote.
refused Q｢"\c[nosuch]"｣, X::Comp::AdHoc, 'Unrecognized character name [nosuch]';
refused Q｢"\c[LF, nosuch]"｣, X::Comp::AdHoc, 'Unrecognized character name [nosuch]';
refused Q｢"\c[LATIN  SMALL LETTER A]"｣, X::Comp::AdHoc,
    'Unrecognized character name [LATIN  SMALL LETTER A]';
refused Q｢qq{\c[nosuch]}｣, X::Comp::AdHoc, 'Unrecognized character name [nosuch]';
refused Q｢Q:b{\c[nosuch]}｣, X::Comp::AdHoc, 'Unrecognized character name [nosuch]';
refused Q｢<<\c[nosuch]>>｣, X::Comp::AdHoc, 'Unrecognized character name [nosuch]';
refused Q｢$_ = "a"; s/a/\c[nosuch]/｣, X::Comp::AdHoc, 'Unrecognized character name [nosuch]';
refused Q｢$_ = "a"; tr/a/\c[nosuch]/｣, X::Comp::AdHoc, 'Unrecognized character name [nosuch]';
refused $_, X::Comp::AdHoc, $character
    for Q｢"\c[]"｣, Q｢"\c[ ]"｣, Q｢"\c[LF,]"｣, Q｢"\c[12ab]"｣, Q｢"\c[1.5]"｣, Q｢"\c[-1]"｣,
        Q｢"\c[<control-0041>]"｣, Q｢"\c!"｣, Q｢"\ca"｣, Q｢"\c "｣;
refused Q｢"\o[8]"｣, X::Comp::AdHoc, "'8' is not a valid number";
refused Q｢"\o9"｣, X::Comp::AdHoc, "'9' is not a valid number";
refused Q｢"\x[110000]"｣, X::AdHoc, 'chr codepoint 1114112 (0x110000) is out of bounds';
refused Q｢"\x[zz]"｣, X::Backslash::UnrecognizedSequence, Q｢Unrecognized backslash sequence: '\x'｣;
refused Q｢"\8"｣, X::Backslash::UnrecognizedSequence,
    Q｢Unrecognized backslash sequence: '\8'. Did you mean $7?｣;

# In a regex.
refused $_, X::Comp::AdHoc, "Unrecognized character name 'nosuch'"
    for Q｢/\c[nosuch]/｣, Q｢/\C[nosuch]/｣, Q｢/<[\c[nosuch]]>/｣, Q｢/<[\c[LF,nosuch]]>/｣,
        Q｢/<[a..\c[nosuch]]>/｣, Q｢m/\c[nosuch]/｣, Q｢token { \c[nosuch] }｣,
        Q｢my token t { \c[nosuch] }｣;
refused Q｢/"\c[nosuch]"/｣, X::Comp::AdHoc, 'Unrecognized character name [nosuch]';
refused $_, X::Comp::AdHoc, $character for Q｢/\c[]/｣, Q｢/\c!/｣, Q｢/\ca/｣, Q｢/<[\c!]>/｣;
refused $_, X::Comp::AdHoc, Q｢Unrecognized backslash sequence: '\x'｣
    for Q｢/\x[zz]/｣, Q｢/\x[41,zz]/｣, Q｢/\x/｣;
refused Q｢/\X/｣, X::Comp::AdHoc, Q｢Unrecognized backslash sequence: '\X'｣;
refused Q｢/\q/｣, X::Comp::AdHoc, Q｢Unrecognized backslash sequence: '\q'｣;
refused $_, X::Comp::AdHoc, "'8' is not a valid number" for Q｢/\o[1,8]/｣, Q｢/<[\o[8]]>/｣;
refused Q｢/\8/｣, X::Backslash::UnrecognizedSequence,
    Q｢Unrecognized backslash sequence: '\8'. Did you mean $7?｣;

# What stays an escape.
is "\c[1_0]\c[0b1000001]\c[ LF ]\c65", "\nA\nA", 'integers and names in \c[]';
is "\c@\cA\cZ\c?".ords, (0, 1, 26, 127), 'control characters';
is '\c[nosuch]', '\\' ~ 'c[nosuch]', 'a single-quoted string has no \c';
ok "\x[1]" ~~ /^\cA$/, 'a control character in a regex';
ok "\x[7f]" ~~ /^\c?$/, '\c? in a regex';
ok "\n" ~~ /^\c[1_0]$/, 'an underscore in a regex number';
ok "x" ~~ /^<[\x]>$/, '\x without a number is the letter in a class';
is ~("ab" ~~ /^\C[LATIN SMALL LETTER X,LATIN SMALL LETTER Y]/), 'a', 'a negated list matches one character';
is ~("xa" ~~ /^\X[78,79]/), 'x', 'where the whole run does not start';
nok "xy" ~~ /^\X[78,79]/, 'and refuses the run';
ok "A" ~~ /^"\o[101]"$/, 'an octal number in a quoted regex term';


# A flag answers to the name of its region alone.
is-deeply "\c[united states]".ords, (0x1F1FA, 0x1F1F8), 'the name of a region is its flag';
is-deeply "\c[canada, semicolon]".ords, (0x1F1E8, 0x1F1E6, 0x3B), 'also in a list';
is-deeply "\c[turkey]".ords, (0x1F983,), 'an emoji of that name comes first';
is-deeply "\c[flag: Japan]".ords, (0x1F1EF, 0x1F1F5), 'the full name';

done-testing;
