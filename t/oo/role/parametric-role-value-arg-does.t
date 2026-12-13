use Test;

# An instance of a class that composes a parametric role with a VALUE
# argument smartmatches, and `.does`, that curried role (#21979).
# WebService::FootballData's `does-ok $obj, Role::ID['team']`.

plan 12;

role P[$n] { method n { $n } }
class G does P['a'] { }
ok  G.new ~~ P['a'],       'instance ~~ R[<string>]';
nok G.new ~~ P['b'],       'a different string does not match';
nok G.new ~~ P["'a'"],     'the quoted spelling is not the argument';
ok  G.new.does(P['a']),    '.does(R[<string>])';
nok G.new.does(P['b']),    '.does with a different string';
ok  G ~~ P['a'],           'the type object still matches';

role Q[Str $n = 'self'] { }
class F { also does Q['team']; }
ok  F.new ~~ Q['team'],    'a typed, defaulted value parameter';
ok  F.new.does(Q['team']), '.does on it';

role R[$n] { }
class H does R["x y"] { }
ok H.new ~~ R["x y"],      'a double-quoted argument with a space';

role N[Int $n] { }
class I does N[3] { }
ok I.new ~~ N[3],          'an Int argument still matches';
ok I.new.does(N[3]),       '.does with an Int argument';

role S[::T] { }
class E does S[Int] { }
ok E.new.does(S[Int]),     'a type argument still matches';
