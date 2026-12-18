use Test;

# A typed declaration skips its env probes for a rebinding of the type name
# while no lexical type of that spelling and no foreign binding of the name
# exist anywhere in the process (#22407). These pin the cases where one
# appears after the declaration has already run many times.

plan 8;

class Pt { method who { 'global' } }

sub decl($v) { my Pt $p = $v; $p.who }

is decl(Pt.new), 'global', 'before any shadow' for ^1;
decl(Pt.new) for ^50;

# A lexical class of the same spelling, declared at run time.
my $inner = EVAL q:to/END/;
    my class Pt { method who { 'lexical' } }
    sub inner-decl($v) { my Pt $p = $v; $p.who }
    inner-decl(Pt.new)
    END
is $inner, 'lexical', 'a lexical class declared later is honoured';
is decl(Pt.new), 'global', 'the global declaration still names the global class';
my $global = Pt.new;
throws-like { EVAL q[my class Pt { }; my Pt $p = $global] }, X::TypeCheck::Assignment,
    'the lexical class is a different type';

# A constant rebinding of another spelling, declared at run time.
class Qt { method who { 'Qt' } }
sub qdecl($v) { my Qt $q = $v; $q.who }
qdecl(Qt.new) for ^50;
is EVAL(q[my constant Qt = Int; my Qt $q = 7; $q]), 7, 'a constant alias renames the spelling';
throws-like { EVAL q[my constant Qt = Int; my Qt $q = 'x'] }, X::TypeCheck::Assignment,
    'the alias is checked';
is qdecl(Qt.new), 'Qt', 'the outer declaration is unchanged';

# A lexical class declared in a routine that runs after the global
# declaration has warmed up.
sub with-lexical() {
    my class Qt { method who { 'inner Qt' } }
    my Qt $q = Qt.new;
    $q.who
}
is with-lexical(), 'inner Qt', 'a routine-local class of the same spelling';
