use Test;
use lib $?FILE.IO.parent(3).add('lib').Str;
use EndsWithExportPackage;
use TypeConstantOfNative;
use EnumKeyInDoBlock;

# Modules that REA dists have and that did not load (#25222, #25224, #25225,
# #25227, #25229, #25230).

plan 7;

ok "ab" ~~ LongText, 'a unit may end with a `my package EXPORT::DEFAULT`';
nok "a" ~~ LongText, 'and what it exports is the subset';

class Glyph { has FT_Pos ($.x, $.y); has FT_Pos $.z }
is Glyph.^attributes.elems, 3, 'an imported constant is the type of a list of attributes';
like Glyph.^attributes[0].type.^name, / 'long' $ /, 'and means the type that it holds';

is EnumKeyInDoBlock.other, 5, 'an enum key of a `do` block does not hide an imported class after it';
is EnumKeyInDoBlock.kind, 'NamedLikeAnEnumKey', 'and the enum keeps its key';

my $proc = run $*EXECUTABLE, '-I', $?FILE.IO.parent(3).add('lib').Str,
    '-e', 'use CodeInRegexOfUnitClass; print CodeInRegexOfUnitClass.parsed', :out, :err;
my $err = $proc.err.slurp(:close);
is $proc.out.slurp(:close) ~ $err, '1', 'a method after a regex with code is the unit class\'s: no warning';
