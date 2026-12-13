use lib 't/lib';
use Test;
use OuterPackageCompound;

# #21572: a compound class name whose head names a package outside the
# declaring one (`class X::OuterPackageCompound::Boom` in a module, `X` being
# CORE's) is installed into that package, as rakudo does: the intermediate
# `X::OuterPackageCompound` is a package the importer can name, and its stash
# holds the class. A top-level compound declaration creates its intermediate
# packages the same way.
plan 8;

is X::OuterPackageCompound.^name, 'X::OuterPackageCompound',
    'the intermediate package exists under the outer package';
is-deeply X::OuterPackageCompound.WHO.keys.List, ('Boom',),
    'its stash holds the class';
is X::OuterPackageCompound::Boom.^name, 'OuterPackageCompound::X::OuterPackageCompound::Boom',
    'the class keeps the name the module composed';
throws-like { boom() }, X::OuterPackageCompound::Boom,
    'the importer matches the exception by the written name';

class Local::Mine::Boom { }
is Local::Mine.^name, 'Local::Mine', 'a top-level compound class declares its middle package';
is-deeply Local::Mine.WHO.keys.List, ('Boom',), 'whose stash holds the class';
is Local.^name, 'Local', 'and its outermost package';

module Inner { class X::InnerOnly::B { } }
is-deeply X::InnerOnly.WHO.keys.List, ('B',),
    'an inline module installs into the outer package too';

