use Test;

plan 6;

# An element store into a `$` variable bound (`:=`) to an `is Hash`
# instance stores into the instance: it keeps its class and identity (#21626).
class MyH is Hash {}

{
    my $t := MyH.new;
    my $which = $t.WHICH;
    $t<a> = 1;
    is $t.^name, 'MyH', 'the bound instance keeps its class';
    is $t<a>, 1, 'the element is stored';
    is $t.WHICH, $which, 'it is the same object';
}

{
    my $r := MyH.new;
    my $x := $r;
    $r<a> = 1;
    is-deeply ($r.^name, $x.^name, $x<a>), ('MyH', 'MyH', 1), 'another binding sees the store';
}

{
    my $u := Stash.new;
    $u<k> := 1;
    is $u.^name, 'Stash', 'a bound Stash keeps its class on an element bind';
}

sub in-routine { my $q := MyH.new; $q<z> = 2; ($q.^name, $q<z>) }
is-deeply in-routine(), ('MyH', 2), 'inside a routine';
