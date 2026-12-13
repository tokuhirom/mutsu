use v6;
# A string-literal `use lib` path: the parser learns a used module's types at
# parse time, and only a literal path reaches the parse-time search path.
use lib 't/lib';
use Test;
use RenamedUnit::X;

# A module loaded as `RenamedUnit::X` whose file declares `unit module
# RenamedUnit` declares `class X::Renamed::Stopped`. rakudo installs it into
# CORE's `X` package, so the importer's `when X::Renamed::Stopped { }` names a
# type and does not gobble its block. The parse used to look for the module's
# global installs under the name it was loaded as only, missed this one, and
# rejected the `when` (Vikna's `Vikna::CommandHandling`, #21896).

plan 3;

{
    my $r = "no";
    given X::Renamed::Stopped.new {
        when X::Renamed::Stopped { $r = "matched" }
        default { $r = "default" }
    }
    is $r, "matched", 'a CORE X:: install from a renamed unit matches in when';
}

sub go {
    CATCH { when X::Renamed::Stopped { return "caught " ~ .message } }
    X::Renamed::Stopped.new.throw;
}
is go(), "caught stopped", 'a CATCH when on it catches the exception';

is X::Renamed::Stopped.^name, 'RenamedUnit::X::Renamed::Stopped',
    'the type keeps the name of the package it was declared in';
