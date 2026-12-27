use Test;
use lib 't/lib';

plan 22;

# A `use` puts names in the scope it stands in; the scope cannot declare them
# again (#25116).

sub refused(Str $code, Str $symbol) {
    throws-like $code, X::Redeclaration, :$symbol, "refused: $code";
}

refused 'use Test; class Test { }', 'Test';
refused 'need Test; class Test { }', 'Test';
refused 'class Test { }; use Test;', 'Test';
refused 'use Test; my \Test = 1;', 'Test';
refused 'use InstalledNames; class InstalledColor { }', 'InstalledColor';
refused 'use InstalledNames; class InstalledSubset { }', 'InstalledSubset';
refused 'use InstalledNames; constant InstalledConstant = 4;', 'InstalledConstant';
refused 'use InstalledNames; class InstalledRole { }', 'InstalledRole';
refused 'use InstalledNames; class InstalledGrammar { }', 'InstalledGrammar';
refused 'use InstalledNames; class ExportedClass { }', 'ExportedClass';
refused 'use InstalledNames; class Nested { }', 'Nested';
refused '{ use InstalledNames; class InstalledRole { } }', 'InstalledRole';

sub accepted(Str $code) {
    lives-ok { EVAL $code }, "accepted: $code";
}

accepted 'use InstalledNames; { class InstalledRole { }; InstalledRole.new }';
accepted 'use InstalledNames; class HiddenClass { }';
accepted 'use InstalledNames; class Inside { }';
accepted 'use InstalledNames; role InstalledRole[::T] { }';
accepted 'use InstalledNames; package InstalledPackage { }';
accepted 'use InstalledNames; sub InstalledRole() { }';
accepted 'need InstalledNames; class ExportedClass { }';

is Test.^name, 'Test', 'the package of a used Test is a term';
is EVAL('use Test; Test.^name'), 'Test', 'in an EVAL too';

sub warned(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $code, :out, :err;
    $proc.out.slurp(:close);
    $proc.err.slurp(:close);
}

like warned('use InstalledNames; enum Other <installed-red fresh>;'),
    /"Potential difficulties" .* "Redeclaration of symbol 'installed-red'."/,
    'an enum value of an imported name is a worry';
