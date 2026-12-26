use Test;

# A role mixed into a list, a range or a hash does not hide its elements
# from the methods, operators and subscripts that read them.

plan 49;

role R { }

for (3, 1, 2) but R, [3, 1, 2] but R -> $v {
    my $what = $v.^name;
    is $v.head(2), (3, 1), "$what: head";
    is $v.produce(&[+]), (3, 4, 6), "$what: produce";
    is $v.combinations(2).elems, 3, "$what: combinations";
    is $v.batch(2).elems, 2, "$what: batch";
    is $v.classify(* %% 2).elems, 2, "$what: classify";
    is $v[1..*], (1, 2), "$what: an open slice";
    is $v[0, 2]:kv, (0, 3, 2, 2), "$what: a slice with :kv";
    is $v[]:v.elems, 3, "$what: a zen slice with :v";
    is ($v »+» 1), (4, 2, 3), "$what: a hyper operator";
    is (-« $v), (-3, -1, -2), "$what: a hyper prefix";
    is $v».succ, (4, 2, 3), "$what: a hyper method call";
    ok $v ~~ (3, 1, 2), "$what: matches a list";
    nok $v ~~ (3, 1), "$what: does not match another list";
}

{
    my $v = (1..3) but R;
    is $v.sort, (1, 2, 3), 'range: sort';
    is $v.first(* > 1), 2, 'range: first';
    is $v.rotor(2), ((1, 2),), 'range: rotor';
    is $v.map(* + 1), (2, 3, 4), 'range: map';
    is $v.map(* + 1).elems, 3, 'range: map gives every element';
    is $v[1..*], (2, 3), 'range: an open slice';
    is ($v »+» 1).elems, 3, 'range: a hyper operator';
}

{
    my $v = %(a => 1, b => 2) but R;
    is $v<a>:kv, ('a', 1), 'hash: :kv';
    is $v<a>:k, 'a', 'hash: :k';
    is-deeply ($v<a>:p), (a => 1), 'hash: :p';
    is $v{*}.sort, (1, 2), 'hash: a whatever slice';
    is $v.classify(*.key).elems, 2, 'hash: classify';
    is $v.Hash<b>, 2, 'hash: Hash';
    is $v<a>:delete, 1, 'hash: :delete answers the value';
    is $v.elems, 1, 'hash: :delete removes the key';
}

ok bag(1, 1, 2) but R ~~ set(1, 2), 'a Bag matches a Set';
ok ((a => 1) but R) ~~ (a => 1), 'a Pair matches a Pair';

# A role with its own way to read the elements is asked.
{
    my role Own {
        method iterator { (7, 8, 9).iterator }
        method head($n) { "head $n" }
        method AT-POS($i) { "at $i" }
    }
    my $v = (1, 2, 3) but Own;
    is $v.map(* + 1), (8, 9, 10), 'map reads the iterator of the role';
    is $v.head(2), 'head 2', 'head of the role';
    is $v[1], 'at 1', 'AT-POS of the role';
}

is ((1, 2, 3) but role { method elems { 99 } }).elems, 99, 'elems of the role';
is-deeply [1, 2] but R ~~ [1, 2], True, 'an Array matches an Array';
is ((1, 2, 3) but R).join('-'), '1-2-3', 'join';
