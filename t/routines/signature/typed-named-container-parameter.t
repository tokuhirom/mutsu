use Test;

# `Int :@x` and `Int :%x`: a named container parameter with an element type.

plan 43;

sub arr(Int :@x) { @x }
sub hsh(Int :%h) { %h }
sub req(Int :@x!) { @x.sum }
sub two($p, Int :@x, Str :@s) { "$p {@x.elems} {@s.elems}" }
sub nat(int :@x) { @x[0] + 1 }
class C {
    method arr(Int :@x) { @x }
    method hsh(Int :%h) { %h }
    method req(Int :@x!) { @x.sum }
    method nat(num :@x) { @x[1] }
    method push(Int :@x, :$v) { @x.push($v); @x.elems }
}
my $c = C.new;

for 'sub' => -> *%n { arr(|%n) }, 'method' => -> *%n { $c.arr(|%n) } -> (:key($what), :value(&call)) {
    my Int @i = 1, 2;
    is-deeply call(x => @i), @i, "$what: the array";
    ok call(x => @i) =:= @i || call(x => @i).WHICH eq @i.WHICH, "$what: is the caller's";
    is call(x => @i).of.^name, "Int", "$what: of its type";
    is call().elems, 0, "$what: omitted, an empty array";
    is call().of.^name, "Int", "$what: of the declared type";
    my @u = 1, 2;
    throws-like { call(x => @u) }, X::TypeCheck::Binding::Parameter, "$what: an untyped array is refused";
    my Str @s = "a", "b";
    throws-like { call(x => @s) }, X::TypeCheck::Binding::Parameter, "$what: an array of another type is refused";
    throws-like { call(x => 5) }, X::TypeCheck::Binding::Parameter, "$what: a number is refused";
}

{
    my Int @i = 1, 2;
    for ^3 { arr(x => @i).push($_) }
    is-deeply [|@i], [1, 2, 0, 1, 2], 'a push reaches the array of the caller';
    throws-like { arr(x => @i).push("a") }, X::TypeCheck, 'which keeps its type';
    is $c.push(x => @i, v => 9), 6, 'a push in a method';
    is @i.tail, 9, 'reaches the array too';
    throws-like { $c.push(x => @i, v => "s") }, X::TypeCheck, 'and is checked';
    is-deeply arr(:x(@i)), @i, 'the colonpair spelling';
    my Int @x = 4, 5;
    is-deeply arr(:@x), @x, 'the variable of the same name';
    is req(:@x), 9, 'a required one';
    is $c.req(:@x), 9, 'a required one of a method';
    throws-like { req(|()) }, Exception, 'which is missing';
    throws-like { $c.req() }, X::AdHoc, 'which is missing in a method call';
}

{
    my Int %h = a => 1;
    is-deeply hsh(:%h), %h, 'a hash';
    hsh(:%h)<b> = 2;
    is %h<b>, 2, 'which is the one of the caller';
    throws-like { hsh(:%h)<c> = "x" }, X::TypeCheck, 'and keeps its type';
    is hsh().of.^name, 'Int', 'an omitted hash has the declared type';
    is $c.hsh(:%h)<a>, 1, 'a hash given to a method';
    is $c.hsh().elems, 0, 'an omitted one';
    my %u = a => 1;
    throws-like { hsh(h => %u) }, X::TypeCheck::Binding::Parameter, 'an untyped hash is refused';
}

{
    my Int @x = 1, 2, 3;
    my Str @s = 'a', 'b';
    is two('p', :@x, :@s), 'p 3 2', 'two, after a positional';
    is two('p', :@s), 'p 0 2', 'the first omitted';
    is two('p'), 'p 0 0', 'both omitted';
    my int @n = 6, 7;
    is nat(x => @n), 7, 'a native array';
    throws-like { nat(x => @x) }, X::TypeCheck::Binding::Parameter, 'an Int array is no native one';
    my num @f = 1e0, 2.5e0;
    is $c.nat(x => @f), 2.5e0, 'a native array given to a method';
    my UInt @p = 1, 2;
    is arr(x => @p).elems, 2, 'an array of a narrower type';
    subset Small of Int where * < 100;
    my Small @m = 1, 2;
    is arr(x => @m).elems, 2, 'an array of a subset';
    is arr(x => Array[Int].new(1, 2)).elems, 2, 'an array made by its type';
}
