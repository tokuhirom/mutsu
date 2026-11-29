use Test;

plan 19;

class NamedAggregate {
    has @.items;
    has %.lookup;
    method private-array-name { @!items.VAR.name }
    method private-hash-name { %!lookup.VAR.name }
    method bind-items(@source) { @!items := @source }
}

my $empty = NamedAggregate.new;
is $empty.items.VAR.name, '@!items', 'empty array attribute keeps its descriptor through the accessor';
is $empty.lookup.VAR.name, '%!lookup', 'empty hash attribute keeps its descriptor through the accessor';
is $empty.private-array-name, '@!items', 'private array read agrees with the accessor';
is $empty.private-hash-name, '%!lookup', 'private hash read agrees with the accessor';

my @source = 1, 2;
my %source = a => 1;
my $supplied = NamedAggregate.new(items => @source, lookup => %source);
is $supplied.items.VAR.name, '@!items', 'array constructor argument is copied into the attribute container';
is $supplied.lookup.VAR.name, '%!lookup', 'hash constructor argument is copied into the attribute container';
is @source.VAR.name, '@source', 'constructing the object does not rename the source array';
is %source.VAR.name, '%source', 'constructing the object does not rename the source hash';

$empty.bind-items(@source);
is $empty.items.VAR.name, '@source', 'explicit attribute binding preserves the source container descriptor';

class DefaultAggregate {
    has @.items = 7;
    has %.lookup = a => 1;
}
my $default = DefaultAggregate.new;
is $default.items.VAR.name, '@!items', 'array attribute initializer names the owning container';
is $default.lookup.VAR.name, '%!lookup', 'hash attribute initializer names the owning container';

class BlessedAggregate {
    has @.items;
    has %.lookup;
    method make { self.bless }
    submethod BUILD { @!items.push(3) }
}
my $blessed = BlessedAggregate.make;
is $blessed.items.VAR.name, '@!items', 'bless names the array attribute container';
is $blessed.lookup.VAR.name, '%!lookup', 'bless names the hash attribute container';

my @outside = 1, 2;
class DeferredAggregate {
    has @.items = @outside;
    has %.lookup = a => 1;
    submethod BUILD { }
}
my $deferred = DeferredAggregate.new;
is $deferred.items.VAR.name, '@!items', 'post-BUILD array initializer names the attribute container';
is $deferred.lookup.VAR.name, '%!lookup', 'post-BUILD hash initializer names the attribute container';
is @outside.VAR.name, '@outside', 'post-BUILD initializer does not rename its source array';

my $second = DefaultAggregate.new;
is $second.items.VAR.name, '@!items', 'each instance receives its own named array container';

my @initial = 4, 5;
class ExternalDefault {
    has @.items = @initial;
}
is ExternalDefault.new.items.VAR.name, '@!items', 'array initializer names the attribute instead of its source';
is @initial.VAR.name, '@initial', 'array initializer does not rename its source';
