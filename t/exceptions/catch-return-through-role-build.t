use Test;

# #20090: a `return` in a CATCH that handles an exception thrown by a role's
# `submethod BUILD` (run by `does`) returns from the CATCH's routine. The role
# submethod runner took any `return` for the submethod's own and swallowed it,
# so the routine went on (Grid's `has-subgrid` answered a column count for an
# index list that is not a subgrid).
plan 9;

role R { submethod BUILD { die "r" } }

sub scalar-target { my $a = 1; $a does R; "ok"; CATCH { return "caught" } }
is scalar-target(), "caught", 'a scalar target';

sub array-target { my @a = 1; @a does R; "ok"; CATCH { default { return "caught" } } }
is array-target(), "caught", 'an array target';

sub inner-block { my $a = 1; { $a does R; CATCH { default { return "inner" } } }; "after" }
is inner-block(), "inner", 'a CATCH in an inner block returns from the routine';

role P[:$n] { submethod BUILD { die "p" if self.elems != $n } }
sub sized(@v, $n) { my @s = @v; @s does P[:$n]; return @s.elems; CATCH { return -1 } }
is sized([1, 2, 3], 3), 3, 'a parameterized role that accepts';
is sized([1, 2, 3], 4), -1, 'and one whose BUILD dies';

role Q { submethod BUILD { return; die "never" } }
my $q = 5;
lives-ok { $q does Q }, 'the submethod\'s own return still ends it';

role T { submethod TWEAK { die "t" } }
sub tweak-dies { my $a = 1; $a does T; "ok"; CATCH { default { return "tweak" } } }
is tweak-dies(), "tweak", 'a TWEAK that dies, too';

role S { submethod BUILD { die "s"; CATCH { default { return } } } }
sub own-catch { my $a = 1; $a does S; "own" }
is own-catch(), "own", 'a CATCH inside BUILD still ends only BUILD';

my %h;
sub hash-target { %h does R; "ok"; CATCH { default { return "hash" } } }
is hash-target(), "hash", 'a hash target';
