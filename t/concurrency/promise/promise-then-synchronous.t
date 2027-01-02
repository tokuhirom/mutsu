use Test;

# `.then(:synchronous)`, `.andthen` and `.orelse` with it run the code in the
# thread that settles the promise, before `keep` returns (#26116).

plan 11;

{
    my $p = Promise.new;
    my @order;
    $p.then({ @order.push: 'then' }, :synchronous);
    $p.keep(1);
    @order.push: 'kept';
    is @order.join(' '), 'then kept', 'keep returns after the code ran';
}
{
    my $p = Promise.new;
    my $q = $p.then({ .result + 7 }, :synchronous);
    is $q.status, Planned, 'nothing ran yet';
    $p.keep(1);
    is $q.status, Kept, 'kept at once';
    is $q.result, 8, 'the code got the promise';
}
{
    my $p = Promise.new;
    my $and = $p.andthen({ 5 }, :synchronous);
    my $or = $p.orelse({ .cause.message }, :synchronous);
    $p.break('z');
    is $and.status, Broken, 'andthen of a broken promise';
    is $or.status, Kept, 'orelse of a broken promise';
    is $or.result, 'z', 'orelse got the cause';
}
{
    my $p = Promise.new;
    my $n = 0;
    $p.then({ $n++ }, :synchronous) for ^3;
    $p.keep(1);
    is $n, 3, 'several in a row';
}
{
    my $p = Promise.start({ 1 });
    my $q = $p.then({ $*THREAD.id }, :synchronous);
    await $p;
    ok $p.status ~~ Kept, 'a promise of a start';
}
is await(Promise.in(0.01).then({ 5 }, :synchronous)), 5, 'a timer';
is await(Promise.kept(5).then({ .result + 1 }, synchronous => False)), 6, 'synchronous => False';
