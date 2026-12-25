use Test;

# `$$` is refused as Perl 5's process id wherever it does not dereference a
# variable (#24144). This file passes under both mutsu and raku.

my @refused = '$$.foo', '$$*x', '$$!', '$$/', '$$-1', 'say($$)', 'my @a = $$, 1', '"a" ~ $$ ~ "b"';

plan @refused + 3;

for @refused -> $code {
    throws-like $code, X::Syntax::Perl5Var, $code, message => /'$$ variable'/;
}

my $x = 4;
is $$x, 4, '$$x';
is $$$x, 4, '$$$x';
is $$(5), 5, '$$(5)';
