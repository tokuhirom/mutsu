use Test;

# A `Systemic` object as a regex subject is matched as its `.Str`, its name:
# `given $*KERNEL { when /linux/ { ... } }` (System::Stats::MEMUsage).

plan 4;

my $name = $*KERNEL.Str;
ok ($*KERNEL ~~ / $name /), '$*KERNEL ~~ /name/';
is $*KERNEL.match(/.+/).Str, $name, '.match reads the name';
my $hit = do given $*KERNEL { when / $name / { 'hit' }; default { 'miss' } };
is $hit, 'hit', 'given/when with a regex';
my $d = $*DISTRO.Str; ok ($*DISTRO ~~ / $d /), q[$*DISTRO too];
