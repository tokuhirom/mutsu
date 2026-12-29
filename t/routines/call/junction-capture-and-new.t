use Test;

plan 12;

my $j = any(1, 2);
is-deeply $j.Capture, \(), 'Mu.Capture sees no public attributes';
is-deeply all(1, 2).Capture, \(), 'an all junction has an empty Capture';
is-deeply any().Capture, \(), 'Capture also binds an empty junction';
is-deeply none(1).Capture(:extra), \(), 'a named argument is accepted';
throws-like { $j.Capture(3) }, Exception, message => /'Too many positionals'/;
throws-like { $j.new }, X::Multi::NoMatch, message => /'new(Int:D: )' .* 'Junction'/;
throws-like { any('a', 2).new(3) }, X::Multi::NoMatch, message => /'new(Str:D: Int:D)'/;
is $j.new('all', [3, 4]).raku, 'all(3, 4)', 'constructor binds the whole invocant';
is $j.new((3, 4), :type<one>).raku, 'one(3, 4)', 'named type';
is any().new.raku, 'any()', 'a failed dispatch has no eigenstates to retry';
is all().new('one', 3).raku, 'one(3)', 'a valid call on an empty junction';
is $j.succ.raku, 'any(2, 3)', 'ordinary methods still thread';
