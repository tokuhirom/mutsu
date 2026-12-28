use v6;
use Test;

# Perl constructs are refused with what to write instead, wherever they stand
# (#25211).

sub refused($code, $type, $message) {
    throws-like { EVAL $code }, $type, message => { .contains($message) }, $code;
}

subtest 'a modifier behind a match or a substitution' => {
    for i => ':i', g => ':g', x => 'normal default whitespace', c => ':c or :p',
        m => '^^ and $$ anchors', s => '. or \N' {
        refused "'a' ~~ /a/{.key}", X::Obsolete, "Unsupported use of /{.key}. In Raku please use: {.value}.";
    }
    refused '<a b>.grep(/a/i)', X::Obsolete, 'use: :i.';
    refused '"a" ~~ m/a/gi', X::Obsolete, 'use of /g.';
    refused '"a" ~~ rx/a/i', X::Obsolete, 'use: :i.';
    refused 'my $s = "a"; $s ~~ s/a/b/g', X::Obsolete, 'use: :g.';
    refused 'my $s = "a"; $s ~~ ss/a/b/g', X::Obsolete, 'use: :g.';
    refused 'S/a/b/i given "a"', X::Obsolete, 'use: :i.';
    is ("a" ~~ /a/ if 1), 'a', 'a word after a space is no modifier';
}

subtest 'a dereference block' => {
    refused '"a @{[1]} b"', X::Obsolete, 'use: @([1]) for hard ref or';
    refused 'my $x; "${$x}"', X::Obsolete, 'use: $($x) for hard ref or';
    refused '"${x}"', X::Obsolete, 'use: {$x}.';
    refused '"@{hosts}"', X::Obsolete, 'use: {@hosts}.';
    refused 'say ${x}', X::Obsolete, 'use: $x.';
    refused 'say @{x}', X::Obsolete, 'use: @x.';
    refused 'my $s = "a"; $s ~~ s/a/${x}/', X::Obsolete, 'use: {$x}.';
    refused '"a" ~~ /"${x}b"/', X::Obsolete, 'use: {$x}.';
    refused 'my regex r { "@{x}" }', X::Obsolete, 'use: {@x}.';
}

subtest 'a variable of Perl in a string' => {
    refused '"last $#a"', X::Syntax::Perl5Var, '$#a variable; in Raku please use @a.end';
    refused '"last $#a-b"', X::Syntax::Perl5Var, 'use @a-b.end';
    refused '"got $& here"', X::Syntax::Perl5Var, '$& variable';
    refused '"line $. of"', X::Syntax::Perl5Var, '$. variable';
    refused '"status $?"', X::Syntax::Perl5Var, '$? variable';
    refused '"error: $@ here"', X::Syntax::Perl5Var, '$@ variable';
    refused '"a @- b"', X::Syntax::Perl5Var, '@- variable';
    refused '"a %+ b"', X::Syntax::Perl5Var, '%+ variable';
}

subtest 'text that only looks like one' => {
    is "%-10s|%+d", '%-10s|%+' ~ 'd', 'the directives of sprintf';
    is "100% & a@b.c", '100% & a' ~ '@b.c', 'a percent sign and an address';
    is "a %-b @-", 'a %-b ' ~ '@-', 'a sign at the end or before a word';
    is ("abc" ~~ /"a%+b"/), Nil, 'in a regex';
    my $s = "abc";
    $s ~~ s/b/100% - $s @ b/;
    is $s, 'a100% - abc @ bc', 'in a replacement';
}

subtest 'the place of the error' => {
    sub place($code) { try EVAL $code; $!.?pre ~ '|' ~ $!.?post }
    is place('my $x = "a @{[1]} b"'), 'my $x = "a @{[1]}| b"', 'behind the block';
    is place('my $x = "a $#a b"'), 'my $x = "a $#a| b"', 'behind the variable';
    is place('my $x = /a/i;'), 'my $x = /a/i|;', 'behind the modifier';
    is place('my $x = 1 ?? 2 : 3;'), 'my $x = 1 |?? 2 : 3;', 'before the ??';
}

done-testing;
