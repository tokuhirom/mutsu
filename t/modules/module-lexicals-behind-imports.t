use Test;
use lib 't/lib-import-families';
use Fam::Types;
use Fam::Traits;
use Fam::IntPart;
use Fam::StrPart;
use Fam::Tagged ();
use Fam::Order;
use Fam::Staged;
use Fam::Format :FORMAT;
use Fam::Command;

# What a unit gets from several modules at once, and what the modules' own
# lexicals mean when their code runs for that unit.

plan 24;

# An attribute's type is imported; its trait comes from another module.
{
    class Holder {
        has Message $.one is field(1);
        has Message @.many is field(2);
        has Message:D $.sure is field(3) = Message.new;
        has Message %.named is field(4);
        has Int %.keyed{Message} is field(5);
    }
    my %type = Holder.^attributes.map: { .name => .type };
    ok %type<$!one> === Message, 'the type of a scalar attribute with a trait';
    ok %type<@!many>.of === Message, '... of an array attribute';
    is %type<$!sure>.^name, 'Fam::Types::Message:D', '... with a smiley';
    ok %type<%!named>.of === Message, '... of a hash attribute';
    ok %type<%!keyed>.keyof === Message, '... and the key type';
    ok %type<%!keyed>.of === Int, '... beside the value type';
    is Holder.^attributes[0].type.new.q, 'message', 'the type can be instantiated';
}

# Two modules export candidates of one multi, and equal constants.
is part(1), 'int 1', 'the candidate of the first module';
is part('a'), 'str a', '... and of the second';
is ON-WINDOWS, $*DISTRO.is-win, 'a constant that both modules export';

# `use M ()` asks for nothing, so the names are free.
sub helper { 'program' }
class Thing { method who { 'program' } }
is helper(), 'program', 'an own sub of a name that was not imported';
is Thing.who, 'program', '... and an own class';

# A lexical enum with a qualified name, in a role that another file composes.
{
    class Packed does Packing { }
    is Packed.endian, Native, 'the default argument of the role';
    ok Packed.is-native, 'the enum as the type of a parameter with a default';
    ok Packed.is-native(Native), '... and with an argument';
    nok Packed.is-native(Big), '... of another value';
}

# Routines exported by the body of a method that is running.
staged {
    is process(3), 'proto 3 5', 'a proto exported from a running method';
    is plain(4), 'sub 4 5', '... and a sub';
}

# A regex of a class body interpolates a variable of that body.
is fill('x%a %b'), 'x1 2', 'a regex with a variable of the class body, called from another unit';
is fill('%c'), '%c', '... which does not match';

# A `MAIN` of a module that was not imported is not the program's.
is tool(), 'tool', 'a module with a MAIN under a tag';
for 'use Fam::Command; say tool()'                                => "tool\n",
    'use Fam::Command; multi sub MAIN() { say "own" }'            => "own\n",
    'use Fam::Command; proto MAIN(|) {*}; multi MAIN() { say 3 }' => "3\n" {
    is run($*EXECUTABLE, '-It/lib-import-families', '-e', .key, :out, :err).out.slurp(:close),
        .value, .key;
}
