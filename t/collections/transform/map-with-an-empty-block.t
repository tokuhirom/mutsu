use Test;

# A block without a statement answers Nil, also as a callback.

plan 7;

is-deeply (1, 2).map({;}).List, (Nil, Nil), '.map';
is-deeply (1, 2).map({ ; ; }).List, (Nil, Nil), '.map with several empty statements';
is-deeply (1, 2).grep({;}).List, (), '.grep';
is-deeply (1, 2).first({;}), Nil, '.first';

throws-like { (1, 2).map(*) }, X::Cannot::Map,
    message => "Cannot map a List using '*'\nDid a * (Whatever) get absorbed by a list?",
    '.map refuses a Whatever';
throws-like { (1, 2).map(%(a => 1)) }, X::Cannot::Map,
    message => /'Cannot map a List using a Hash'/, '.map names a hash';
is (1, 2).map({;}).elems, 2, 'one result for each element';
