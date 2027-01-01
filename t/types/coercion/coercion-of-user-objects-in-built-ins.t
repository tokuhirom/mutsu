use Test;
plan 31;

# What the built-in operations read of an object of a user class (#26055).

class C is Cool { }
class CN is Cool { method Numeric { 4 } }
class K { has $.v = 1 }

# --- numbers ---
dies-ok { +C.new }, 'a Cool without a Numeric is no number';
dies-ok { sqrt C.new }, 'sqrt of one';
is +CN.new, 4, 'a Cool with its own Numeric';
is sqrt(CN.new), 2, 'sqrt asks Numeric';
dies-ok { sqrt K.new }, 'an object that is not Cool has no sqrt';

# --- dates and paths ---
class N is Int { }
class S is Str { }
throws-like { Date(C.new) }, X::Coerce::Impossible, 'no Date of a Cool';
is Date(S.new(:value<2020-01-01>)), '2020-01-01', 'a Date of a Str subclass';
is DateTime(N.new(5)), '1970-01-01T00:00:05Z', 'a DateTime of an Int subclass';
throws-like { IO::Path(K.new) }, X::Coerce::Impossible, 'no path of an object';
{
    my class P is Cool { method Str { '/tmp' } }
    is IO::Path(P.new).Str, '/tmp', 'a path of the text of a Cool';
}

# --- captures ---
is \(K.new, 1).gist, '\(K.new(v => 1), 1)', 'a capture shows the .raku of an object';
is \(1, :a(K.new)).gist, '\(1, :a(K.new(v => 1)))', 'a named one too';
is (\(K.new),).gist, '(\(K.new(v => 1)))', 'a capture in a list';

# --- eager ---
is-deeply (eager {a => 1}), (:a(1),), 'eager of a hash is its pairs';
is-deeply (eager set(1)), (1 => True,), 'eager of a set';
is (eager K.new).elems, 1, 'eager of an object is a list of it';
is-deeply (eager Int), (Int,), 'eager of a type object';
is-deeply (eager \(1, 2, :a)), (1, 2), 'eager of a capture';
{
    my class L { method list { (1, 2) } }
    is-deeply (eager L.new), (1, 2), 'eager asks the own list';
    my class E { method eager { 'own' } }
    is (eager E.new), 'own', 'eager asks the own eager';
    my @a = 1, 2;
    is-deeply (eager @a), [1, 2], 'eager of an array is the array';
}

# --- set operators ---
{
    my class L is Cool { method list { (1, 7) } }
    is (L.new (|) 1).elems, 2, 'a Cool with a list is its elements';
    ok 7 (elem) L.new, 'they are its members';
    ok 1 (<=) L.new, 'a subset of them';
    ok (L.new (&) (7,)) eqv set(7), 'an intersection with them';
    my class M { method list { (1, 7) } }
    is (M.new (|) 1).elems, 2, 'an object that is not Cool too';
    ok 7 (elem) M.new, 'its elements are members';
    my class T { method Set { set(8, 9) } }
    is (T.new (|) 1).elems, 3, 'an object with its own Set is that set';
    ok 8 (elem) T.new, 'for a membership too';
}

# --- invert ---
throws-like { K.new.invert }, X::TypeCheck, message => /« K »/, 'invert names the class';
throws-like { [K.new].invert }, X::TypeCheck, message => /« K »/, 'of an element too';
