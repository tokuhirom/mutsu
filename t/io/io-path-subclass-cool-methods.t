use Test;

plan 13;

class MyP is IO::Path {}
my $q = MyP.new("abc/def");

is $q.uc, "ABC/DEF", "Cool .uc on an IO::Path subclass runs on the path";
ok $q.starts-with("a"), ".starts-with on a subclass";
nok $q.ends-with("a"), ".ends-with on a subclass";
is $q.chars, 7, ".chars on a subclass";
is $q.Str, "abc/def", ".Str still the path";
is $q.basename, "def", "IO::Path's own methods are untouched";
is MyP.new('12').Numeric, 12, 'inherited Numeric uses the path basename';
my $numeric-method = IO::Path.^find_method('Numeric');
my $numeric-wrapper = $numeric-method.wrap(-> $self { 77 });
is MyP.new('12').Numeric, 77, 'an inherited wrapper precedes the path owner row';
$numeric-method.unwrap($numeric-wrapper);
is MyP.new('12').Numeric, 12, 'the path owner row answers after unwrap';

my $dir = $*TMPDIR.add("mutsu-owner-path-{$*PID}");
my $made = MyP.new($dir.Str).mkdir;
isa-ok $made, MyP, 'inherited mkdir preserves the concrete class';
ok $dir.d, 'inherited mkdir created the directory';
$dir.rmdir;

class Over is IO::Path { method uc { "mine" } }
is Over.new("x/y").uc, "mine", "a user override still wins";
class OverNumeric is IO::Path { method Numeric { 99 } }
is OverNumeric.new('12').Numeric, 99, 'a user Numeric override wins';
