use Test;

plan 5;

# The loaded unit a parse-time `use` reads names the types the load made
# visible (#17558 plan A.2): every global type the module's body declared --
# a class, a role, a package, a grammar, an enum, a subset -- and the bare
# name of each type it exports under the `use`'s tags. `MUTSU_TRACE=scan`
# names every type the static scan of the module's source supplies that the
# loaded unit does not; that is the measurement plan A reads before a
# compiling parse stops scanning.

my $dir = $*TMPDIR.add("loaded-facts-types-{$*PID}-{now.Int}");
$dir.mkdir;
$dir.add('LoadedTypeFamily.rakumod').spurt(q:to/END/);
unit module LoadedTypeFamily;
class Cls { }
role Rol { }
package Pkg { class Inner { } }
grammar Gram { token TOP { a } }
enum Enm <ea eb>;
subset Sub of Int where * > 0;
my class Lex is export { }
my class LexTagged is export(:extra) { }
END

sub traced($code) {
    my $proc = run $*EXECUTABLE, "-I$dir", '-e', $code, :out, :err,
        :env(%*ENV, MUTSU_TRACE => 'scan');
    ($proc.out.slurp(:close), $proc.err.slurp(:close))
}

my ($out, $err) = traced(q:to/END/);
use LoadedTypeFamily;
print LoadedTypeFamily::Cls.^name, ' ', LoadedTypeFamily::Enm::ea, ' ', 3 ~~ LoadedTypeFamily::Sub, ' ', Lex.^name;
END
is $out, 'LoadedTypeFamily::Cls ea True LoadedTypeFamily::Lex', 'the module\'s types are visible';
my @scan-only = $err.lines.grep(/'scan-only type of LoadedTypeFamily: '/).map(*.split(': ', 2)[1]);
my @qualified = <Cls Rol Pkg Pkg::Inner Gram Enm Sub>.map({ "LoadedTypeFamily::$_" });
is-deeply @scan-only.grep(* eq any(@qualified)).List, (),
    'the loaded unit names each global type the body declared';
nok @scan-only.grep('Lex'), 'and the bare name of an exported type';

($out, $err) = traced('use LoadedTypeFamily :extra; print LexTagged.^name');
is $out, 'LoadedTypeFamily::LexTagged', 'a tagged type export imports under its tag';
nok $err.lines.grep(/'scan-only type of LoadedTypeFamily: LexTagged'/),
    'the loaded unit names it for that use';

END {
    if $dir.d {
        .unlink for $dir.dir;
        $dir.rmdir;
    }
}
