use Test;

# A parameter's type is the class visible where the signature is written. A
# caller's `my class` that only shares its name is another type (#23111).

plan 31;

class C { method who { 'outer' } }

sub plain(C $x)            { $x.who }
sub definite(C:D $x)       { $x.who }
sub copied(C $x is copy)   { $x.who }
sub returned($x --> C)     { $x }
sub named(C :$x)           { $x.who }
sub stored($x)             { my C $y = $x; $y.who }
multi sub candidate(C:D $x) { $x.who }
my &routine = sub (C $x) { $x.who };
my &pointy  = -> C $x { $x.who };
class K {
    has C $.a is rw;
    method plain(C $x)      { $x.who }
    method definite(C:D $x) { $x.who }
    method returned($x --> C) { $x }
    method store($x)        { $!a = $x }
}
class Built { has C $.a; submethod BUILD { } }

sub refused(&code, $what) {
    my $error = 'nothing';
    { code(); CATCH { default { $error = .^name } } }
    like $error, / ^ 'X::' [ TypeCheck | 'Multi::NoMatch' ] /, "refused: $what";
}

for 1, 2 -> $pass {
    my class C { method who { 'inner' } }
    refused { plain(C.new) },        "a parameter, call $pass";
    refused { definite(C.new) },     "a :D parameter, call $pass";
    refused { candidate(C.new) },    "a multi candidate, call $pass";
    refused { K.plain(C.new) },      "a method parameter, call $pass";
    refused { K.definite(C.new) },   "a :D method parameter, call $pass";
}
{
    my class C { method who { 'inner' } }
    refused { copied(C.new) },       'an is copy parameter';
    refused { named(x => C.new) },   'a named parameter';
    refused { returned(C.new) },     'a return type';
    refused { routine(C.new) },      'an anonymous sub';
    refused { pointy(C.new) },       'a pointy block';
    refused { stored(C.new) },       'a typed variable';
    refused { K.new(a => C.new) },   'an attribute of .new';
    my $k = K.new;
    refused { $k.a = C.new },        'an attribute store';
    refused { $k.store(C.new) },     'an attribute store in a method';
    refused { K.returned(C.new) },   'the return type of a method';
    is $k.a.who, 'outer',            'an unset attribute holds the declared class';
    is Built.new.a.who, 'outer',     'after a BUILD too';
    $k.a = OUTER::C.new;
    $k.a = Nil;
    is $k.a.who, 'outer',            'and after a store of Nil';
    is (try { K.returned(C.new); CATCH { default { .message } } }) // $!.message,
        'Type check failed for return value; expected C but got C (C.new)', 'the message names the class';
}
is plain(C.new), 'outer', 'the declared class is accepted';
is candidate(C.new), 'outer', 'by a multi too';
is K.new(a => C.new).a.who, 'outer', 'and by an attribute';

{
    my class D { method who { 'first' } }
    sub lexical(D $x) { $x.who }
    my class E { method m(D $x) { $x.who } }
    {
        my class D { method who { 'second' } }
        refused { lexical(D.new) }, 'between two lexical classes';
        refused { E.m(D.new) },     'and in a method';
    }
    is lexical(D.new), 'first', 'the first is accepted';
    is E.m(D.new), 'first', 'and by the method';
}
