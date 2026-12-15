use Test;

# CompUnit::Repository::Installation.install records a META whose lists sit in
# item containers (as zef and builders assemble them) as JSON lists, not as
# their space-joined `.Str`. A `resources` list written as one string lost
# every native library: `%?RESOURCES<libraries/Foo>` of the installed module
# resolved to nothing and its `is native` subs failed (#21074).

plan 5;

my $tmp = $*TMPDIR.add("mutsu-inst-lists-" ~ $*PID ~ "-" ~ (^1000000).pick);
$tmp.mkdir;
LEAVE { run 'rm', '-rf', $tmp.absolute }

my $dist-dir = $tmp.add('dist-src');
$dist-dir.add('lib').mkdir;
$dist-dir.add('resources').mkdir;
$dist-dir.add('lib/Listed.rakumod').spurt: "unit module Listed;\n";
$dist-dir.add('resources/one.txt').spurt: "1\n";
$dist-dir.add('resources/two.txt').spurt: "2\n";

# Shaped like zef's Zef::Distribution::Local: the META is parsed from JSON and
# also spread into the constructor (`|%(%meta.grep(...))`), which leaves its
# lists in item containers.
class ListedDist does Distribution {
    has %!meta;
    has $.depends;
    has $.resources;
    has IO::Path $.prefix;
    submethod TWEAK(:%!meta) {}
    method meta { %!meta }
    method content($name-path) { $!prefix.add($name-path).open(:bin) }
}
my %meta = Rakudo::Internals::JSON.from-json: q:to/META/;
    { "name": "Listed", "version": "0.0.1", "auth": "zef:test", "api": "0",
      "provides": { "Listed": "lib/Listed.rakumod" },
      "depends": [ "Foo", "Bar:ver<1.0+>" ],
      "resources": [ "one.txt", "two.txt" ] }
    META
my $dist = ListedDist.bless(prefix => $dist-dir, |%(%meta.grep(?*.value.elems)), :%meta);

my $prefix = $tmp.add('repo');
$prefix.mkdir;
my $repo = CompUnit::Repository::Installation.new(prefix => $prefix);
lives-ok { $repo.install($dist, :force) }, 'installs';

my $candidate = $repo.candidates('Listed').head;
is $candidate.meta<depends>.elems, 2, '`depends` stays a list of two';
is $candidate.meta<depends>[1], 'Bar:ver<1.0+>', 'its entries are kept';
is $candidate.meta<resources>.elems, 2, '`resources` stays a list of two';
is $candidate.meta<resources>.sort.List, ('one.txt', 'two.txt'), 'its entries are kept';
