use Test;

plan 6;

# Modules read the VM's release to tell which names rakudo's own classes have:
# UML::Translators expects `Metamodel::ClassHOW` from 2026.12 on, and
# `Perl6::Metamodel::ClassHOW` before.
my %config = $*VM.config;
isa-ok %config{$_}, Str, "$_ is a Str" for <version versionmajor versionminor versionpatch>;
ok %config<version>.starts-with("%config<versionmajor>.%config<versionminor>"), 'version starts with its parts';

my $renamed = %config<versionmajor>.Int > 2026
    || %config<versionmajor>.Int == 2026 && %config<versionminor>.Int > 11;
is Int.HOW.^name, ($renamed ?? '' !! 'Perl6::') ~ 'Metamodel::ClassHOW',
    'the names of the metaclasses are those of that release';
