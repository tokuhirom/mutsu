use v6.e.PREVIEW;
use Test;

# From 6.e on a regex, or a branch of one, of nothing but modifiers is refused.
# Rakudo does so since 2026.12.

plan 19;

sub refused(Str $code, @modifiers, Bool $branch) {
    throws-like $code, X::Syntax::Regex::SolitaryModifier,
        "$code is refused",
        modifiers => { .join(' ') eq @modifiers.join(' ') },
        branch    => { .so == $branch };
}

refused '/ :i | foo /', [':i'], True;
refused '/ foo || :i(0) :s || bar /', [':i(0)', ':s'], True;
refused '/ foo & :!ignorecase /', [':!ignorecase'], True;
refused '/ :i && foo /', [':i'], True;
refused '/ :i: | foo /', [':i'], True;
refused "/ :dba('a b') | foo /", [":dba('a b')"], True;
refused '/ :i /', [':i'], False;
refused '/ foo [ :i ] /', [':i'], False;
refused '/ foo <?before :i> /', [':i'], False;
refused 'my token t { :i | foo }', [':i'], True;
refused 'grammar G { rule r { a | :i } }', [':i'], True;

throws-like '/ :i | foo /', X::Syntax::Regex::NullRegex, 'it is a null regex',
    message => / 'modifier :i does not' .* ':i [ ... ]' /;

{
    try EVAL '/ :i | foo | :s /';
    isa-ok $!, X::Comp::Group, 'each such branch is refused';
    like $!.message, / ':i [ ... ]' .* ':s [ ... ]' /, 'by its name';
}

is 'foo' ~~ / :my $x; | foo /, 'foo', 'a declaration is an atom';
is 'foo' ~~ / :i { } | foo /, 'foo', 'so is a block';
is 'FOO' ~~ m:i/ | foo /, 'FOO', 'a modifier outside the regex is no branch';
is 'BAR' ~~ / :i [ | foo | bar ] /, 'BAR', 'a modifier ahead of a group is fine';

like X::Syntax::Regex::SolitaryModifier.new(:modifiers[':i', ':s'], :branch).message,
    / 'modifiers :i :s do not' .* 'apply' \s+ 'them' /, 'the message by hand';
