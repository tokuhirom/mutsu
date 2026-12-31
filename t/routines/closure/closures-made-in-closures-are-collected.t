use Test;

# A closure made by another closure keeps what it captured through that one's
# capture. The cycle collector did not look there, so a variable holding such a
# closure and named by it was never freed.

plan 9;

my $destroyed = 0;
class Token { has $.id; submethod DESTROY { $destroyed++ } }

sub collected(&make) {
    $destroyed = 0;
    for ^50 { my $made = make() }
    $*VM.request-garbage-collection;
    $*VM.request-garbage-collection;
    $destroyed >= 48
}

ok collected({
    my $t = Token.new; my @a;
    @a[0] = { my &inner = { @a.elems + $t.id }; &inner };
    @a[1] = @a[0].();
    1
}), 'a closure made by a closure';

ok collected({
    my $t = Token.new; my @a;
    my &outer = { my $z = 1; my &middle = { my &inner = { @a.elems + $z + $t.id }; &inner }; &middle };
    @a[0] = outer()();
    @a[1] = outer();
    1
}), 'three deep';

ok collected({
    my $t = Token.new; my %h;
    my &outer = -> $k { -> $v { %h{$k} = $v; $t.id } };
    %h<x> = outer('y');
    %h<x>(outer('z'));
    1
}), 'one that has been called';

sub routine() {
    my $t = Token.new; my @a;
    @a[0] = { my &inner = { @a.elems + $t.id }; &inner };
    @a[1] = @a[0].();
    1
}
ok collected(&routine), 'the same in a routine';

ok collected({
    my $t = Token.new; my @a;
    my $s = (1..Inf).map({ $t.id; @a.elems + $_ });
    @a[0] = $s;
    $s[2];
    1
}), 'the block of a lazy map';

# What is still reachable stays.
{
    my @keep;
    $destroyed = 0;
    for ^20 -> $i {
        my $t = Token.new(id => $i); my @a;
        @a[0] = { my &inner = { @a.elems * 100 + $t.id }; &inner };
        @a[1] = @a[0].();
        @keep.push(@a[1]);
    }
    $*VM.request-garbage-collection;
    is $destroyed, 0, 'a closure in use keeps its variables';
    is @keep.map({ .() }).join(','), (200..219).join(','), 'with their values';
    my &again = @keep[3];
    @keep = ();
    $*VM.request-garbage-collection;
    is again(), 203, 'also after its siblings are gone';
    ok $destroyed <= 19, 'and its token is not destroyed';
}
