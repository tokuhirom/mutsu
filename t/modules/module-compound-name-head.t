use Test;

# `unit module M; role Opt { }; class Opt::Flag does Opt { }`: after
# `use M`, the bare `Opt` names the role `M::Opt`, as `Opt::Flag` names the
# class (#20505).

plan 6;

use lib 't/lib';
use CompoundNameHead::Opts;
use CompoundNameHead::Set;

is Opt.^name, 'CompoundNameHead::Opts::Opt', 'the head names the role';
is Opt::Flag.^name, 'CompoundNameHead::Opts::Opt::Flag', 'the nested class';
ok Opt::Flag.new ~~ Opt, 'the class does the role';

my Opt @a;
@a.push: Opt::Count.new(n => 2);
is @a[0].n, 2, 'a type constraint written with the head';

my $set = OptSet.new.add(Opt::Flag.new).add(Opt::Count.new);
is $set.options.elems, 2, 'another module typed with the head (Getopt::Advance shape)';
is $set.options.map(*.kind).join(','), 'opt,opt', 'and its elements';
