use Test;

# `.map`, `.grep` and `.first` on a variable that holds one plain value get the
# value, not its container, so the callback's `$_` is read-only. The write used
# to be lost without a word. Every row was compared with rakudo 2026.11.

plan 29;

sub got(&code) { my $answer = code(); $answer.raku }

throws-like { my $x = 1; $x.map({ $_++ }).eager; $x }, Exception, 'my $x = 1; $x.map({ $_++ }).eager; $x';
throws-like { my $x = 1; $x.map({ $_ = 5 }).eager; $x }, Exception, 'my $x = 1; $x.map({ $_ = 5 }).eager; $x';
throws-like { my $x = 1; $x.grep({ $_ = 5 }).eager; $x }, Exception, 'my $x = 1; $x.grep({ $_ = 5 }).eager; $x';
throws-like { my $x = 1; $x.first({ $_++ }); $x }, Exception, 'my $x = 1; $x.first({ $_++ }); $x';
is got({ my $x = 1; ($x,).map({ $_++ }).eager; $x }), '2', 'my $x = 1; ($x,).map({ $_++ }).eager; $x';
throws-like { my $x = 1; ($x,2)[0].map({ $_++ }).eager; $x }, Exception, 'my $x = 1; ($x,2)[0].map({ $_++ }).eager; $x';
is got({ my $x = 1; for $x { $_++ }; $x }), '2', 'my $x = 1; for $x { $_++ }; $x';
is got({ my $x = 1; for $x.list { $_++ }; $x }), '2', 'my $x = 1; for $x.list { $_++ }; $x';
throws-like { my $x = 1; for ($x xx 2) { $_++ }; $x }, Exception, 'my $x = 1; for ($x xx 2) { $_++ }; $x';
throws-like { my $x = 1; my @r := ($x xx 2).List; @r[0]++; $x }, Exception, 'my $x = 1; my @r := ($x xx 2).List; @r[0]++; $x';
throws-like { my @a = 5; @a[0].map({ $_++ }).eager; @a }, Exception, 'my @a = 5; @a[0].map({ $_++ }).eager; @a';
throws-like { 3.map({ $_++ }).eager }, Exception, '3.map({ $_++ }).eager';
is got({ my $x = [1,2]; $x.map({ $_++ }).eager; $x }), '$[2, 3]', 'my $x = [1,2]; $x.map({ $_++ }).eager; $x';
throws-like { my $x = 1; $x.List.map({ $_++ }).eager; $x }, Exception, 'my $x = 1; $x.List.map({ $_++ }).eager; $x';
throws-like { my $x = 1; $x.cache.map({ $_++ }).eager; $x }, Exception, 'my $x = 1; $x.cache.map({ $_++ }).eager; $x';
is got({ my $x = 1; $x.duckmap({ $_++ }); $x }), '1', 'my $x = 1; $x.duckmap({ $_++ }); $x';
is got({ my $x = 1; $x.sort({ $_++ }); $x }), '1', 'my $x = 1; $x.sort({ $_++ }); $x';
is got({ my $x = 1; map { $_++ }, $x; $x }), '2', 'my $x = 1; map { $_++ }, $x; $x';
is got({ my $x = 1; (map { $_++ }, $x).eager; $x }), '2', 'my $x = 1; (map { $_++ }, $x).eager; $x';
is got({ my $x = 1; grep { $_++ }, $x; $x }), '2', 'my $x = 1; grep { $_++ }, $x; $x';
throws-like { my $x = 1; $x.flatmap({ $_++ }).eager; $x }, Exception, 'my $x = 1; $x.flatmap({ $_++ }).eager; $x';
throws-like { my $x = 1; $x.values.map({ $_++ }).eager; $x }, Exception, 'my $x = 1; $x.values.map({ $_++ }).eager; $x';
throws-like { my $x = 1; $x.map({ .++ }).eager; $x }, Exception, 'my $x = 1; $x.map({ .++ }).eager; $x';
throws-like { my $x = "a"; $x.map({ s/a/b/ }).eager; $x }, Exception, 'my $x = "a"; $x.map({ s/a/b/ }).eager; $x';
is got({ my $x = [1,2]; $x.grep({ $_++ }).eager; $x }), '$[2, 3]', 'my $x = [1,2]; $x.grep({ $_++ }).eager; $x';
is got({ my $x = 5; $x.grep(* > 3).List }), '$(5,)', '$x.grep(* > 3)';
is got({ my $x = 5; $x.grep(* > 3, :k).List }), '$(0,)', '$x.grep(* > 3, :k)';
is got({ my $x = 5; $x.first(* > 3) }), '5', '$x.first(* > 3)';
is got({ my $x = 5; $x.map(-> $y is copy { $y++; $y }).List }), '$(6,)', '$x.map(-> $y is copy { ... })';
