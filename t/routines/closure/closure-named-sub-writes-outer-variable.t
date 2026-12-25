use Test;

# A named sub that assigns a variable of the scope around it assigns the
# container the variable is bound to when the sub runs (#23904), also when the
# block that declares the sub outlives its creation (#23982).

plan 29;

{
    sub f() { my $a = 1; my $b = 2; my sub set($v) { $a = $v }; $a := $b; set(4); ($a, $b) }
    is f().join(' '), '4 4', 'a nested sub writes the container the variable was rebound to';
}
{
    sub f() { my $a = 1; my $b = 2; my sub set($v) { $a = $v }; set(3); $a := $b; set(4); ($a, $b) }
    is f().join(' '), '4 4', '... also when it ran before the rebind';
    is f().join(' '), '4 4', '... and in the next activation';
}
{
    sub f() {
        my $a = 1; my $b = 2;
        my sub set($v) { $a = $v }
        my sub get { $a }
        $a := $b;
        set(4);
        $b = 7;
        ($a, $b, get)
    }
    is f().join(' '), '7 7 7', 'the two variables stay one container after the write';
}
{
    sub f() {
        my $a = 1; my $b = 2; my $c = 3;
        my sub set($v) { $a = $v }
        for $b, $c -> $x is rw { $a := $x; set(4) }
        ($a, $b, $c)
    }
    is f().join(' '), '4 4 4', 'each rebind sends the write to its own source';
}
{
    my $a = 1; my $b = 2;
    my sub set($v) { $a = $v }
    $a := $b;
    set(4);
    is "$a $b", '4 4', 'a sub in a block';
}
{
    sub f() { my Int $a = 1; my Int $b = 2; my sub set($v) { $a = $v }; $a := $b; set(4); dies-ok { set('x') }, 'the type of the container is checked'; ($a, $b) }
    is f().join(' '), '4 4', '... and a refused value leaves it alone';
}
{
    class C { method f() { my $a = 1; my $b = 2; my sub set($v) { $a = $v }; $a := $b; set(4); "$a $b" } }
    is C.f, '4 4', 'a sub in a method';
}
{
    sub f() { my $a = 1; my %h = x => 2; my sub set($v) { $a = $v }; $a := %h<x>; set(4); "$a %h<x>" }
    is f(), '4 4', 'the variable bound to a hash element';
}
{
    sub f() { my $a = 1; my $h = {x => 2}; my sub set($v) { $a = $v }; $a = $h; set(4); "$a $h<x>" }
    is f(), '4 2', 'a variable that only holds a container is assigned itself';
}

{
    my $i = 0;
    my @r = gather { sub f { $i++ }; f(); f(); take $i };
    is @r, [2], 'gather: the sub and the block share the variable';
    is $i, 2, '... and so does the scope outside';
}
{
    my $i = 0;
    my @r = gather { my sub f { $i = 5 }; f(); take $i };
    is @r, [5], 'gather: an assignment in a `my sub`';
    is $i, 5, '... seen outside';
}
{
    my $i = 0;
    my @r = gather { sub f { while $i < 3 { take $i++ } }; while $i < 3 { f() } };
    is @r, [0, 1, 2], 'gather: a loop on the variable ends';
}
{
    my $i = 0;
    await start { my sub f { $i = 5 }; f(); 1 };
    is $i, 5, 'start';
}
{
    my $i = 0;
    my @a;
    @a.push: { my sub f { $i++ }; f(); $i };
    @a[0]();
    is @a[0](), 2, 'a block stored in an array';
    is $i, 2, '... and the outside';
}
{
    my $i = 0;
    my %h = a => { my sub f { my sub g { $i = 5 }; g() }; f(); 1 };
    %h<a>();
    is $i, 5, 'a sub in a sub in a stored block';
}
{
    my $i = 0;
    my %h = a => { if True { my sub f { $i = 5 }; f() } };
    %h<a>();
    is $i, 5, 'a sub in an inner block of a stored block';
}
{
    my $i = 0;
    my @r = gather for ^3 { my sub f { $i++ }; f(); take $i };
    is @r, [1, 2, 3], 'gather for: one variable through all iterations';
    is $i, 3, '... and outside';
}
{
    my $i = 0;
    my @r = lazy (^3).map({ my sub f { $i++ }; f(); $i });
    is @r[2], 3, 'a lazy map';
    is $i, 3, '... and outside';
}
{
    sub t($i is copy) { my @r = gather { my sub f { $i++ }; f(); f(); take $i }; "@r[] $i" }
    is t(3), '5 5', 'an `is copy` parameter';
    is t(1), '3 3', '... each call has its own';
}
{
    my @subs = (^3).map: -> $n { my $i = $n; -> { my sub f { $i += 10 }; f(); $i } };
    is @subs.map({ $_() }).join(' '), '10 11 12', 'each iteration has its own variable';
    is @subs.map({ $_() }).join(' '), '20 21 22', '... which it keeps';
}
