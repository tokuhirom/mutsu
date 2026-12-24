use Test;

# The values of an enum's members, and what introspection says of an enum.

plan 29;

enum Me (:!Lies, :Truth);
is-deeply Truth.value, True, 'a member may be a Bool';
is-deeply Lies.value, False, 'and False';
is-deeply Lies.pair, (Lies => False), 'its pair';
is-deeply Me(True), Truth, 'found by its value';
is Truth.Str, 'Truth', '.Str is its key';

enum Count (az => 'az', 'bz', 'cz');
is-deeply (az, bz, cz)>>.value.List, ('az', 'ba', 'bb'), 'values count on as .succ does';

enum Half (h => 1.5, 'i');
is-deeply i.value, 2.5, 'also from a Rat';

throws-like 'my enum Bad (a => 1, b => "x")', Exception, 'members have one type';

enum Day <Sun Mon>;
is Mon.can('key')[0](Mon), 'Mon', 'key is found by can';
is-deeply Mon.can('value')[0](Mon), 1, 'value too';
ok Day.can('pick'), 'on the enum too';
nok Mon.can('nosuch'), 'a name no method has';
nok Mon.can('Mon'), 'a member is no method';
is Day.^find_method('succ')(Sun), Mon, '.^find_method';
is Mon.^lookup('key').name, 'key', '.^lookup';
is Day.^methods(:local).map(*.name).sort.join(' '),
    'ACCEPTS CALL-ME COERCE Int Numeric Real Str WHICH clone enums gist key kv new pair pick pred raku roll succ value',
    '.^methods(:local)';
ok Day.^methods.elems > 21, '.^methods has those of Int too';

is-deeply Bool.^enum_values, %(False => 0, True => 1), 'Bool.^enum_values';
is Bool.^enum_from_value(1), True, 'Bool.^enum_from_value';

# A name that two enums have: the bare name dies, the long ones work.
my $two = 'my enum One <x pa pb>; my enum Two <y pa pc>; ';
{
    try EVAL $two ~ 'my $v = pa; $v.Str';
    isa-ok $!, X::PoisonedAlias, 'the bare name';
    is $!.alias, 'pa', '.alias';
    is $!.package-name, 'Two', '.package-name';
    is $!.package-type, 'enum', '.package-type';
}
is-deeply EVAL($two ~ '(+One::pa, +Two::pa, +pb, +pc)'), (1, 1, 2, 2), 'the long names and the others';
is EVAL('my enum Same <Same other>; +other'), 1, 'a member with the name of its enum';
throws-like 'my enum Kind <a b>; my class a { }', X::Redeclaration, 'a type with the name of a member';

# An enum of the same name with other members, one EVAL after the other.
is-deeply (EVAL('my enum Again <aa ab>; +ab'), EVAL('my enum Again <ba bb bc>; +bc'), EVAL('my enum Again <ca>; +ca')),
    (1, 2, 0), 'an enum declared anew has its new members';

# A name two enums of one EVAL share is refused there only.
throws-like 'my enum One <pa pb>; my enum Two <pb pc>; pb', X::PoisonedAlias,
    'a member name of two enums is refused';
is EVAL('my enum One <pb pd>; my enum Two <pa pc>; +pd ~ +pb'), '10',
    'and is usable in the next EVAL that declares it once';
