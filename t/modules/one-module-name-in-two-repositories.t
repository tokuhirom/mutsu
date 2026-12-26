use v6;
use Test;

# Two repositories may each hold a file for one module name. Each `need`
# answers its own compunit, with symbols of its own (#24534).

plan 25;

my $root = $*TMPDIR.add("mutsu-two-repos-$*PID-{(1e9 * rand).Int}");
LEAVE {
    sub remove(IO::Path $path) {
        if $path.d { remove($_) for $path.dir; $path.rmdir } else { $path.unlink }
    }
    remove($root) if $root.e;
}

sub module-file($repo, $path, $source) {
    my $file = $root.add($repo).add($path);
    $file.parent.mkdir;
    $file.spurt: $source.subst('NAME', $repo, :g);
}
for <one two three> -> $repo {
    module-file $repo, 'Laws.rakumod', q:to/END/;
        unit module Laws;
        our $v = 'NAME';
        my $count = 0;
        our sub name { 'NAME' }
        our class C { method m { 'NAME ' ~ name() } }
        our sub next { name() ~ ++$count ~ C.new.m ~ $v }
        sub ex is export { 'ex-NAME' }
        our constant K = 'NAME-k';
        END
    module-file $repo, 'Cls.rakumod', q:to/END/;
        unit class Cls;
        has $.x = 'NAME';
        method m { $!x ~ helper() }
        sub helper { ' helper-NAME' }
        END
    module-file $repo, 'Deep/Name.rakumod', q:to/END/;
        unit module Deep::Name;
        our sub name { 'NAME' ~ Deep::Name::own() }
        our sub own { ' own-NAME' }
        END
    module-file $repo, 'Plain.rakumod', q:to/END/;
        class PC { method m { pf() } }
        our sub pf is export { 'pf-NAME' }
        sub q2 is export { 'q2-NAME ' ~ pf() }
        my $x = 'NAME';
        our $ox is export = 'ox-NAME';
        sub EXPORT(|) { Map.new('&hook' => sub { $x }) }
        END
}

sub load($repo, $name) {
    CompUnit::Repository::FileSystem.new(prefix => $root.add($repo).absolute)
        .need(CompUnit::DependencySpecification.new(:short-name($name)))
}
sub both($name) { <one two>.map({ load($_, $name).handle }).eager }

my @laws = <one two>.map({ load($_, 'Laws') });
my @who = @laws.map({ $(.handle.globalish-package<Laws>.WHO) });
is-deeply @who.map({ .<&name>() }).List, <one two>, 'each unit has its own routine';
is @who[0]<&next>(), 'one1one oneone', 'the first unit reads its own symbols';
is @who[1]<&next>(), 'two1two twotwo', 'the second unit reads its own symbols';
is @who[1]<&next>(), 'two2two twotwo', 'and keeps its own state';
is @who[0]<&next>(), 'one2one oneone', 'which the first unit does not share';
is-deeply @who.map({ .<$v> }).List, <one two>, 'our variables';
is-deeply @who.map({ .<K> }).List, <one-k two-k>, 'constants';
nok @who[0]<C> === @who[1]<C>, 'two classes';
is-deeply @laws.map({ .handle.export-package<ALL>.WHO<&ex>() }).List, <ex-one ex-two>,
    'exported routines';
ok load('two', 'Laws').handle.globalish-package<Laws>.WHO<C> === @who[1]<C>,
    'the same file is loaded once';
is load('three', 'Laws').handle.globalish-package<Laws>.WHO<&next>(), 'three1three threethree',
    'a third file';

my @cls = both('Cls').map({ .globalish-package<Cls> });
is-deeply @cls.map({ .new.m }).List, ('one helper-one', 'two helper-two'), 'a unit class';
is-deeply @cls.map({ .^name }).List, <Cls Cls>, 'which keeps its name';

is-deeply both('Deep::Name').map({ .globalish-package<Deep>.WHO<Name>.WHO<&name>() }).List,
    ('one own-one', 'two own-two'), 'a qualified module name';

my @plain = both('Plain');
is-deeply @plain.map({ .globalish-package<PC>.new.m }).List, <pf-one pf-two>,
    'a class of a file without a package';
is-deeply @plain.map({ .globalish-package<&pf>() }).List, <pf-one pf-two>, 'its our sub';
is-deeply @plain.map({ .globalish-package<$ox> }).List, <ox-one ox-two>, 'its our variable';
is-deeply @plain.map({ .export-sub.().<&hook>() }).List, <one two>, 'its sub EXPORT';
is-deeply @plain.map({ .export-package<DEFAULT>.WHO.keys.sort.List }).List,
    (('$ox', '&pf', '&q2'), ('$ox', '&pf', '&q2')), 'its exports';
is-deeply @plain.map({ .export-package<DEFAULT>.WHO<&q2>() }).List,
    ('q2-one pf-one', 'q2-two pf-two'), 'which run in their own unit';

my @mapped = <three one>.map: {
    CompUnit::Repository::FileSystem.new(prefix => $root.add($_).absolute)
        .need(CompUnit::DependencySpecification.new(:short-name<Cls>)).handle
}
is-deeply @mapped.map({ .globalish-package<Cls>.new.m }).List,
    ('three helper-three', 'one helper-one'), 'units a block loaded';

# Only a `need` loaded the first unit, so the second may be merged.
lives-ok { GLOBAL.WHO.merge-symbols(@laws[1].handle.globalish-package) }, 'merge-symbols';
is ::('Laws').WHO<&name>(), 'two', 'gives the name to the merged unit';
ok GLOBAL.WHO.keys.any eq 'Laws', '... and GLOBAL lists it';
is @laws[0].handle.globalish-package<Laws>.WHO<&name>(), 'one', 'and the other keeps its symbols';
