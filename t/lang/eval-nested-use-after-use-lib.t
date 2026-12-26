use v6;
use Test;

# #24491: a `use` in a block of an EVAL'd unit finds what an earlier
# `use lib` of the unit added.

plan 4;

my $dir = $*TMPDIR.add("mutsu-nested-use-{$*PID}-{now.Num}");
$dir.mkdir;
$dir.add('NestedUseA.rakumod').spurt: "unit module NestedUseA;\nsub nested-a is export \{ 'a' }\n";
# An export hook that follows another statement on its line.
$dir.add('NestedUseB.rakumod').spurt: "my \$x = 5; sub EXPORT() \{ Map.new('&nested-b' => sub \{ \$x }) }\n";
LEAVE { .unlink for $dir.dir(test => *.ends-with('.rakumod')); try $dir.rmdir }

is EVAL("use lib '$dir'; \{ use NestedUseA; nested-a() }"), 'a', 'a use in a block';
is EVAL("use lib '$dir'; use NestedUseB; nested-b()"), 5, 'sub EXPORT after another statement on its line';
my @seen;
EVAL 'unit module NestedUnitC; sub which { $?PACKAGE.^name }; @seen.push(which())';
is-deeply @seen, ['NestedUnitC'], 'the package of an EVALed unit module';
is EVAL("use lib '$dir'; \{ use NestedUseA; }; (try EVAL 'nested-a()') // 'gone'"), 'gone',
    'the import ends with the block';
