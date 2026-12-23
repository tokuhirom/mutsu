use Test;

# A variable's type, and the element and key types of a container, are those of
# the scope that declared it, whatever the storing scope calls by that name
# (#23149).

plan 45;

class C { }
my C $x;
my C $captured;
our C $package;
my C @a;
my C %h;
my %k{C};
my C @shaped[2];
my C @filled = C.new;
class K {
    has C @.l is rw;
    has C %.h is rw;
    method push($v) { @!l.push($v) }
}
sub cap { $captured }

sub refused(&code, $what) {
    my $refused = False;
    {
        code();
        CATCH { default { $refused = .message.contains('expected C but got C') } }
    }
    ok $refused, "$what refuses another scope's C";
}

{
    my class C { }
    refused { $x = C.new },              'a scalar';
    refused { $captured = C.new },       'a captured scalar';
    refused { $package = C.new },        'an our scalar';
    refused { $x := C.new },             'a bind';
    refused { @a.push(C.new) },          'push';
    refused { @a[0] = C.new },           'an element store';
    refused { @a[0, 1] = C.new, C.new }, 'a slice store';
    refused { @a = C.new, },             'an array assignment';
    refused { @a.append(C.new) },        'append';
    refused { @a.unshift(C.new) },       'unshift';
    refused { @a.prepend(C.new) },       'prepend';
    refused { @a.splice(0, 0, C.new) },  'splice';
    refused { @a[5] //= C.new },         'a compound store';
    refused { @a.ASSIGN-POS(0, C.new) }, 'ASSIGN-POS';
    refused { %h<a> = C.new },           'a hash element store';
    refused { %h<a b> = C.new, C.new },  'a hash slice store';
    refused { %h = a => C.new },         'a hash assignment';
    refused { %h.push: 'a' => C.new },   'Hash.push';
    refused { %h.ASSIGN-KEY('a', C.new) }, 'ASSIGN-KEY';
    refused { %k{C.new} = 1 },           'a hash key';
    refused { %k = (C.new) => 1 },       'a key of a hash assignment';
    refused { @shaped[0] = C.new },      'a shaped array';
    refused { $_ = C.new for @filled },  'an element through a loop variable';

    my $k = K.new;
    refused { $k.push(C.new) },          'an attribute array in a method';
    refused { $k.l.push(C.new) },        'an attribute array';
    refused { $k.h<a> = C.new },         'an attribute hash';

    # The scope's own class still fits what this scope declares.
    my C $own; my C @own; my C %own; my %own-key{C};
    my &store = {
        $own = C.new;
        @own.push(C.new);
        @own[1] = C.new;
        %own<a> = C.new;
        %own-key{C.new} = 1;
    };
    lives-ok &store,                                 'variables of the inner class take it';
    lives-ok { @own = C.new, C.new },                'and an assignment of it';
    lives-ok { my C @q := Array[C].new; @q.push(C.new) }, 'and a bound Array[C]';
    lives-ok { Array[C].new(C.new).push(C.new) },    'and an Array[C] value';
    lives-ok { my $h = Hash[C].new; $h<a> = C.new }, 'and a Hash[C] value';
    lives-ok { sub mk(--> Array[C]) { my C @r = C.new; @r }; mk().push(C.new) },
        'and a returned Array[C]';
}

lives-ok { $x = C.new; @a.push(C.new); %h<a> = C.new; %k{C.new} = 1 },
    'the declaring scope stores its own class';
is @a.elems, 1, 'nothing else was stored';

# `ASSIGN-KEY` and `BIND-KEY` check the value type of any typed hash.
{
    my Int %h;
    throws-like { %h.ASSIGN-KEY("a", "x") }, X::TypeCheck::Assignment, 'ASSIGN-KEY checks the value type';
    throws-like { %h.BIND-KEY("a", "x") }, X::TypeCheck::Binding::Parameter, 'BIND-KEY checks the value type';
    is-deeply %h.ASSIGN-KEY("a", Nil), Int, 'ASSIGN-KEY of Nil stores the type object';
    my Int @a;
    is-deeply @a.ASSIGN-POS(0, Nil), Int, 'ASSIGN-POS of Nil answers the type object';
    my Int %d is default(5);
    %d.ASSIGN-KEY("a", Nil);
    is %d<a>, 5, 'ASSIGN-KEY of Nil stores the default';
}

# `Array[C]` of two classes named C are two types.
{
    class Twin { }
    {
        my class Twin { }
        my %k{Twin};
        is %k.^name, 'Hash[Any,Twin]', 'a key type is named as declared';
        nok Array[Twin].new ~~ Array[OUTER::Twin], 'an Array[Twin] is not the outer Array[Twin]';
        nok Array[Twin] ~~ Array[OUTER::Twin], 'nor is its type object';
        ok Array[Twin].new ~~ Array[Twin], 'it is its own Array[Twin]';
    }
}

# A role of a package is named by its qualified name.
{
    package Pkg { role Part { has $.n } }
    my Pkg::Part @p = Pkg::Part.new(:1n);
    @p.push(Pkg::Part.new(:2n));
    is @p.map(*.n).join(' '), '1 2', "an array of a package's role";
    my class Holder { has Pkg::Part $.part }
    is Holder.new(part => Pkg::Part.new(:3n)).part.n, 3, 'and an attribute of one';
}
