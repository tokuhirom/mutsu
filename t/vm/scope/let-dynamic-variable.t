use Test;

# `let` temporizes a dynamic variable (`let $*X = ...`) as `temp` does: the
# value is restored when the block fails, kept when it succeeds. It used to be
# a parse error ("Two terms in a row").

plan 5;

my $*D = 1;
sub show { $*D }

{ let $*D = 2; is show(), 2, 'let $*X assigns the dynamic variable'; }
is show(), 2, 'a successful block keeps the let value';

{ let $*D = 3; Nil }
is show(), 2, 'a failing block restores it';

{ let $*D = 4; die 'x'; CATCH { default { } } }
is show(), 2, 'an exception restores it';

my $*CWD-ish = 'a';
{ let $*CWD-ish = 'b'; }
is $*CWD-ish, 'b', 'a hyphenated dynamic name';
