use Test;

plan 15;

# A store that is refused leaves nothing behind for the next bind.
{
    my @a = 1, 2;
    my %h = a => 1, b => 9;
    my %z = c => 1;
    my $r = 0;
    $r := @a;
    { $r = %h; CATCH { default { pass 'a List bound to a name cannot be assigned' } } };
    my $q := %z.clone;
    $q<b> = 5;
    is-deeply %h, {a => 1, b => 9}, 'the hash that was not assigned is not bound';
    is-deeply $q, {b => 5, c => 1}, 'the name is bound to the clone';
}

{
    my class C { has %.z }
    my @a = 1, 2;
    my %h = a => 1, b => 9;
    my $r := @a;
    my $o = C.new(z => {b => 1});
    { $r = %h; CATCH { default { } } };
    $o.z<b>:delete;
    is-deeply %h, {a => 1, b => 9}, 'a :delete through an accessor reaches its own hash';
    is $o.z.elems, 0, 'and deletes the entry';
}

{
    my Int $r = 0;
    my @v = 1, 2;
    my @w = 3, 4;
    try $r = @v;
    ok $! ~~ X::TypeCheck::Assignment, 'an Array is refused by an Int variable';
    my $q := @w.clone;
    $q.push(5);
    is-deeply @v, [1, 2], 'the refused Array stays as it is';
    is-deeply $q, [3, 4, 5], 'the name is bound to the clone';
}

# An element of a Range is a value.
{
    my $r = 1..3;
    dies-ok { given $r[0] { $_ = 5 } }, 'given $range[0] refuses an assignment';
    dies-ok { given $r[1] { $_++ } }, 'and ++';
    is $r, 1..3, 'the Range is unchanged';
    my @a = 1..3, 4;
    dies-ok { given @a[0][1] { $_ = 5 } }, 'a Range held by an array';
    dies-ok { given ('a'..'c')[1] { $_ = 5 } }, 'a Range of strings';
    is (do given $r[2] { $_ + 1 }), 4, 'the element is readable';
    is (do with $r[7] { 'some' } else { 'none' }), 'none', 'a position past the end';
}
