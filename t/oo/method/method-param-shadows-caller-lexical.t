use Test;

# A method's parameter is bound in the method's own scope. Its frame env sits
# over the caller's, so a caller lexical of the same name must neither leak
# into the method nor be overwritten by the parameter, however the body reads
# it: through its slot, a closure, or a class-body static it shadows.

plan 8;

class C {
    my $pos = 'static';
    method plain($pos) { $pos }
    method closure($pos) { (^2).map({ $pos }).join(',') }
    method static-read() { $pos }
    method nested($pos) { self.plain($pos + 1) ~ ':' ~ $pos }
}

sub caller-with-pos($pos) {
    my $c = C.new;
    (
        $c.plain(10),
        $c.closure(11),
        $c.static-read,
        $c.nested(20),
        $pos,
    )
}

my @r = caller-with-pos('caller');
is @r[0], 10, 'slot read sees the argument, not the caller lexical';
is @r[1], '11,11', 'closure in the method sees the argument';
is @r[2], 'static', 'class-body static is read where no parameter shadows it';
is @r[3], '21:20', 'nested method calls each see their own argument';
is @r[4], 'caller', 'the caller lexical is untouched';

{
    my $pos = 'block';
    is C.new.plain(30), 30, 'block lexical of the same name does not leak in';
    is $pos, 'block', 'block lexical untouched by the call';
}

is (^5).map({ C.new.plain($_) }).join(','), '0,1,2,3,4',
    'repeated calls from a loop see each argument';
