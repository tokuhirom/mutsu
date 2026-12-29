use Test;
use lib 't/lib';
use InnerTypesBesideImports;

# A `my enum` is what its name means in every signature of its scope, also
# where a type of that name is imported.

{
    my enum Way <P Q>;
    sub slurps(Way $d, *@) { $d.key }
    is slurps(P), 'P', 'a sub that needs a whole frame';
    sub answers(--> Way) { my $c = { P }; $c() }
    is answers(), P, 'a return type';

    multi pick-one(Way $d) { 'way' }
    multi pick-one(Int $d) { 'int' }
    is pick-one(P), 'way', 'a multi candidate';
    is pick-one(1), 'int', 'the other candidate';
    proto defined-only($) {*}
    multi defined-only(Way:D $d) { $d.key }
    is defined-only(Q), 'Q', 'a candidate with a smiley';
    is (-> Way $d { $d.key })(Q), 'Q', 'a pointy block';

    class Holder {
        has Way $.way is rw;
        has Way @.list;
        method same(Way $d --> Way) { $d }
        method first(--> Way) { @!list[0] }
    }
    my $holder = Holder.new(:way(P), :list(Q, P));
    is $holder.way, P, 'an attribute';
    is $holder.first, Q, 'the return type of a method';
    is $holder.same(Q), Q, 'a parameter of a method';
    $holder.way = Q;
    is $holder.way, Q, 'an assignment to the attribute';
    dies-ok { $holder.way = 1 }, 'an assignment of another type';
    ok Holder.^attributes[0].type === Way, 'the type that the attribute tells';
}

done-testing;
