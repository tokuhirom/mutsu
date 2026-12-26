use Test;

# A repository's `need` loads a unit and hands back its handle. The unit's
# symbols stay in its `globalish-package` until something merges them: a
# `merge-symbols`, a `use` or a `require`. What its stashes and its `EXPORT`
# package list was compared with rakudo.

plan 17;

my $lib = $*TMPDIR.child("mutsu-repo-need-{$*PID}");
$lib.mkdir;
sub remove($dir) { .d ?? remove($_) !! .unlink for $dir.dir; $dir.rmdir }
END { remove($lib) if $lib }

$lib.child('NeedPlain.rakumod').spurt: q:to/END/;
    our sub np-sub is export { 7 };
    class NpClass is export { };
    subset NpSubset of Int;
    module NpModule { our sub g { 5 } }
    END
$lib.child('NeedUnit.rakumod').spurt: q:to/END/;
    unit module NeedUnit;
    subset S of Int where 5;
    our subset T of Int;
    my subset U of Int;
    class C is export { };
    our sub f { }
    END
$lib.child('NeedLater.rakumod').spurt: 'class NlClass { }';

my $repo = CompUnit::Repository::FileSystem.new(:prefix($lib.Str));
sub load($short-name) {
    $repo.need(CompUnit::DependencySpecification.new(:$short-name)).handle
}

my $plain = load('NeedPlain');
nok ::('NpClass'), 'the class of a needed unit is not visible';
nok ::('NpModule'), 'nor is its module';
nok ::('NpSubset'), 'nor is its subset';
nok GLOBAL::<NpClass>:exists, 'and GLOBAL does not list it';

my $globalish = $plain.globalish-package;
is $globalish.keys.grep(/Np|np/).sort.join(' '), '&np-sub NpClass NpModule NpSubset',
    'its globalish package lists every symbol';
is $globalish<NpClass>.new.^name, 'NpClass', 'and gives access to the class';
is $globalish<NpModule>.WHO<&g>(), 5, 'and to the routine of the module';
is $plain.export-package<DEFAULT>.WHO.keys.sort.join(' '), '&np-sub NpClass',
    'its export package lists what it exports';

my $unit = load('NeedUnit');
nok ::('NeedUnit'), 'a needed `unit module` is not visible';
nok ::('NeedUnit::C'), 'nor is a class in it';
is $unit.globalish-package<NeedUnit>.WHO.keys.sort.join(' '), '&f C EXPORT S T',
    'the stash of the module lists its subsets, but not a `my subset`';

GLOBAL.WHO.merge-symbols($globalish);
is ::('NpClass').^name, 'NpClass', '`merge-symbols` makes the class visible';
is GLOBAL::.keys.grep(/Np|np/).sort.join(' '), '&np-sub NpClass NpModule NpSubset',
    'and GLOBAL lists what was merged';
nok ::('NeedUnit'), 'the other unit stays apart';

load('NeedLater');
nok ::('NlClass'), 'nor is a unit needed after the merge visible';
nok GLOBAL::<EXPORT>:exists, 'GLOBAL lists no EXPORT package';
my subset FileSubset of Int;
nok GLOBAL::<FileSubset>:exists, 'nor a `my subset` of the program';
