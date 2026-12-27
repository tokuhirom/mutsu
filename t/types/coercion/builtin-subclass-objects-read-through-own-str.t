use v6;
use Test;

plan 60;

# An object whose class declares its own Str is read through it wherever a
# built-in wants its text; one whose class is a number, a pair or a Duration
# behaves as that where a built-in wants one (#24805, #24808).

class Text  { method Str { "b" } }
class Count is Int { method Str { "VS" } }
class Cooled is Cool { method Str { "c" } }
class Kept is Pair { }

# Text methods of a number's subclass
my $v = Count.new(5);
is $v.uc, 'VS', '.uc reads the Str';
is $v.chars, 2, '.chars reads the Str';
is $v.join, 'VS', '.join reads the Str';
is $v.comb.raku, '("V", "S").Seq', '.comb reads the Str';
is $v.substr-eq('S', 1), True, '.substr-eq reads the Str';
is $v.fmt('%4s'), '  VS', '.fmt with %s reads the Str';
is $v.fmt('%03d'), '005', '.fmt with %d reads the number';
is ($v, 1).fmt('%s'), 'VS 1', 'List.fmt reads the Str';
is $v + 1, 6, 'arithmetic reads the number';

class Both is Int { method Str { "S" }; method Stringy { "Y" } }
my $both = Both.new(5);
is $both ~ 'x', 'Sx', 'infix ~ reads the Str of a number';
is ~$both, 'Y', 'prefix ~ reads the Stringy';
is ([~] $both, 'a'), 'Sa', 'so does its reduction';

my $mixed = 5 but role { method Str { "VS" } };
is $mixed.uc, 'VS', 'a role mixed into a number: .uc';
is $mixed.chars, 2, 'a role mixed into a number: .chars';
is $mixed.flip, 'SV', 'a role mixed into a number: .flip';

# Regexes
my $t = Text.new;
is ~('abb' ~~ /a $t/), 'ab', '$obj in a regex';
is ~('abb' ~~ /a <$t>/), 'ab', '<$obj> in a regex';
is ~('abb' ~~ /a <{ $t }>/), 'ab', '<{ $obj }> in a regex';
is ~('abb' ~~ /a "$t"/), 'ab', '"$obj" in a regex';
my @t = $t, 'c';
is ~('abb' ~~ /a @t/), 'ab', '@objs in a regex';
is ~('abb' ~~ /a <@t>/), 'ab', '<@objs> in a regex';
is ~('abb' ~~ /a (@t)/)[0], 'b', '(@objs) in a regex';
is 'abcb'.split(/$t/).raku, '("a", "c", "").Seq', '.split on $obj';
is 'abcb'.subst(/<$t>/, '-', :g), 'a-c-', '.subst on <$obj>';
class Meta { method Str { "b+" } }
my $meta = Meta.new;
is ~('abb+' ~~ /<$meta>/), 'bb', '<$obj> is a pattern';
is ~('abb+' ~~ /$meta/), 'b+', '$obj is a literal';
class OnlyStringy { method Stringy { "b" } }
my $only = OnlyStringy.new;
is so('abb' ~~ /<$only>/), True, '<$obj> reads Stringy';
class Dies { method Str { die "no text" } }
my $dies = Dies.new;
throws-like { 'abb' ~~ /$dies/ }, X::AdHoc, message => 'no text', 'a Str that dies';
# (`use Test` lets a string hold code, so this runs in a process without it.)
my $program = q:to/END/;
    class Evil { method Str { '{ print "ran" }' } }
    my $evil = Evil.new;
    try so 'a' ~~ /<$evil>/;
    print $!.^name.substr(0, 23);
    END
is run($*EXECUTABLE, '-e', $program, :out).out.slurp(:close), 'X::SecurityPolicy::Eval',
    'code in the text of an object does not run';

# Arguments of text methods
is 'abc'.contains(Cooled.new), True, '.contains reads the Str of a Cool';
is 'abc'.index(Cooled.new), 2, '.index reads the Str of a Cool';
is 'abc'.chomp(Cooled.new), 'ab', '.chomp reads the Str of a Cool';
is ~'abc'.match(Cooled.new), 'c', '.match reads the Str of a Cool';
is 'abc'.subst(Cooled.new, 'x'), 'abx', '.subst reads the Str of a Cool';
throws-like { 'abc'.chomp(Text.new) }, X::Multi::NoMatch, '.chomp takes nothing but a Cool';
throws-like { 'abc'.contains(Text.new) }, X::Multi::NoMatch, '.contains takes nothing but a Cool';
throws-like { 5.samecase(Text.new) }, X::Multi::NoMatch, 'nor does one of a number';

# Ranges
my $n = Count.new(3);
is (1..$n).list.raku, '(1, 2, 3)', 'a range up to an object that is an Int';
is (1..$n).elems, 3, 'its number of elements';
is (1..$n).is-int, True, 'it is a range of Ints';
is (1..$n).max.^name, 'Count', 'its .max is the object';
is (1..$n).gist, '1..VS', 'its gist shows the object';
my $range = 1..$n;
is $range.item.gist, '1..VS', 'and so does an itemized one';
is (^$n).gist, '^VS', 'so does that of ^$n';
is (^$n).elems, 3, '^$n counts the number';
is ($n..5).list.raku, '(3, 4, 5)', 'a range from such an object';

# Pairs
is (Kept.new('a', 3),).Bag<a>, 3, '.Bag takes an object that is a Pair apart';
is (Kept.new('a', 0),).Set.elems, 0, '.Set takes it apart';
is bag(Kept.new('a', 3)).keys[0].^name, 'Kept', 'bag() keeps it';
is %(b => 1, Kept.new('a', 3))<a>, 3, 'a hash is made of it';
my %h;
%h.push(Kept.new('a', 3));
%h.push(Kept.new('a', 4));
is %h<a>.raku, '$[3, 4]', '%h.push takes it apart';
is (Kept.new('a', 3),).invert.raku, '(3 => "a",).Seq', '.invert takes it';
is Kept.new('a', 3) === Kept.new('a', 3), True, 'it is a value type';
is Kept.new('a', 3) === ('a' => 3), False, 'but no Pair';

# Durations and Instants
class Span is Duration { }
class Moment is Instant { }
is Span.new(3).^name, 'Duration', 'new of a Duration subclass makes a Duration';
is Span.new.^name, 'Span', 'without a number it makes an object';
throws-like { Moment.new }, X::Cannot::New, 'an Instant subclass has no new';
is Moment.from-posix(3).^name, 'Instant', 'its from-posix makes an Instant';

# s<…> of a sigilless hash (#24808)
{
    my \s = { a => 1 };
    s<b> = 2;
    is s<b>, 2, 's<b> = 2 assigns to a sigilless s';
    $_ = 'b';
    s<b> = 3;
    is $_, 'b', 'and leaves the topic alone';
}
