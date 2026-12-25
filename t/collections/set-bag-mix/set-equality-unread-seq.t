use Test;

# Set equality of a Seq that nothing has read yet.

plan 14;

ok  (1,2).map({ $_ }) ≡ (2,1),                      'map ≡ list';
ok  (2,1) ≡ (1,2).map({ $_ }),                      'list ≡ map';
ok  (1,2).map({ $_ }) (==) (2,1),                   'map (==) list';
nok (1,2).map({ $_ }) ≢ (2,1),                      'map ≢ list';
nok (1,2).map({ $_ + 1 }) ≡ (2,1),                  'a map with other elements';
ok  (1..6).grep(* < 4) ≡ (1,2,3),                   'grep ≡ list';
ok  (gather { take 1; take 2 }) ≡ (2,1),            'gather ≡ list';
ok  (1..6).grep(* < 4) ≡ (gather { take 3; take 1; take 2 }), 'grep ≡ gather';
ok  (1,2).map({ $_ }) ≡ (2,1).map({ $_ }),          'map ≡ map';

ok  ([(==)] (1,2).map({ $_ }), (2,1)),              'the reduction';
ok  ([≡] (1,2).map({ $_ }), (2,1), (1,2).map({ $_ })), 'the reduction of three';
is-deeply (((1,2).map({ $_ }), ) Z≡ ((2,1), )).List, (True, ), 'Z≡';
is-deeply (((1,2).map({ $_ }), ) X≡ ((2,1), )).List, (True, ), 'X≡';
ok  infix:<≡>((1,2).map({ $_ }), (2,1)),            'the operator called by name';
