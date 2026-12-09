use lib $?FILE.IO.parent(2).add('lib').Str;
use Test;
use AttrDefaultModuleConstant;

# An attribute default names a constant of its declaring module. A caller's
# constant with the same name must not take its place, however often and from
# wherever `.new` runs (#20613).

plan 6;

constant K = "\x0D\x0A";
constant L = 'caller';

sub mk() { AttrDefaultModuleConstant.new(boundary => 'x'.encode) }

is-deeply mk().begin, Buf.new(13, 10, 120), 'first construction from a sub';
is-deeply mk().begin, Buf.new(13, 10, 120), 'second construction from a sub';
is-deeply AttrDefaultModuleConstant.new(boundary => 'y'.encode).begin,
    Buf.new(13, 10, 121), 'construction at top level';
is mk().label, 'module', 'a Str constant from a sub';
is AttrDefaultModuleConstant.new(boundary => 'z'.encode).label, 'module',
    'a Str constant at top level';
is K, "\x0D\x0A", 'the caller still sees its own constant';
