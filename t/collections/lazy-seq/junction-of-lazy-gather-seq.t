use Test;

# `.any` / `.all` / `.one` / `.none` on a lazy pipe over a gather (`.keys`,
# `.map`, `.grep`) read every element, not only the reified prefix (#22276).

plan 7;

is (gather { take 1; take 2 }).keys.any.raku, 'any(0, 1)', '.keys.any';
is (gather { take 1; take 2 }).map(* + 1).any.raku, 'any(2, 3)', '.map.any';
is (gather { take 1; take 2 }).map(* + 1).all.raku, 'all(2, 3)', '.map.all';
is (gather { take 1; take 2 }).grep(* > 0).one.raku, 'one(1, 2)', '.grep.one';
is (gather { take 1; take 2 }).map(* + 1).none.raku, 'none(2, 3)', '.map.none';

sub scale-pv { gather { take 10; take 20; take 30 } }
ok 2 == scale-pv().keys.any, 'a key matches the junction of keys';
nok 5 == scale-pv().keys.any, 'a missing key does not';
