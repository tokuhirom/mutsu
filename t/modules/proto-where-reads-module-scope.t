use Test;
use lib 't/lib';
use SweepProto;

plan 8;

# A proto's `where` reads the scope that declares the proto (#23453).
is SweepProto::check(64, 3), 'int 3', 'a constant of the module';
is SweepProto::check(64, 'abc'), 'int 3', 'and through samewith';
dies-ok { SweepProto::ask(65) }, 'a value the proto refuses';
is SweepProto::low(3), 'above 2', 'a file-scope variable';
is SweepProto::halved(128), 'half', 'a routine of the module';

# The key type of an attribute is read where the class is declared (#23457).
my $note = SweepProto::Note.new(values => :{ SweepProto::Severity => 'x', SweepProto::Code => 'y' });
is $note.values.values.sort.join, 'xy', 'an enum of the module as the key type';
is SweepProto::Any-Note.new(values => :{ SweepProto::Severity => 1 }).values.elems, 1,
    'without a value type';
throws-like { SweepProto::Note.new(values => :{ 'Code' => 'x' }) },
    X::TypeCheck::Binding::Parameter, 'another key';
