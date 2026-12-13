use Test;

# `eqv` compares two IO::Path objects by what `.raku` renders (Rakudo's
# `Any:D eqv Any:D`), so a `dir` entry, which leaves its SPEC and CWD at the
# defaults, is `eqv` to the same path made with `.IO` or `IO::Path.new`
# (Perl6::Documentable's `recursive-dir` test).

plan 7;

my $dir = $*TMPDIR.add("mutsu-io-path-eqv-$*PID");
$dir.mkdir;
LEAVE { .unlink for $dir.dir; $dir.rmdir }
$dir.add('a.pod6').spurt('x');

my $entry = dir($dir)[0];
my $io = $dir.add('a.pod6').Str.IO;
ok $entry eqv $io, 'a dir entry is eqv to the same path via .IO';
ok [$entry] eqv [$io], '...inside arrays too';
ok "x/a".IO eqv IO::Path.new("x/a"), '.IO is eqv to IO::Path.new';
ok "x/a".IO eqv "x/a".IO, 'the same path twice';
nok "x/a".IO eqv "x/b".IO, 'different paths are not eqv';
nok "x/a".IO eqv IO::Path.new("x/a", :CWD("/")), 'a different CWD is not eqv';
nok "x/a".IO eqv "x/../x/a".IO, 'the path text is compared, not the resolved file';
