use Test;

# `my role T::G` is one role, whatever scope names it (#24689).
plan 5;

my role T::G { method x { 5 } }

sub named { T::G }
sub mixed { (class { }).new but T::G }
sub typed(T::G $value) { $value.x }

ok named() === T::G, 'a sub names the role of its file';
is named().^name, 'T::G', '... by its name';
is mixed().x, 5, 'and mixes it in';
is typed(T::G.new), 5, 'a parameter takes it';
my $closure = { T::G.new ~~ T::G };
ok $closure(), 'a closure names it too';
