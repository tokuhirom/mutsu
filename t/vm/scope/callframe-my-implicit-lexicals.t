use Test;

# `callframe(N).my` holds the `$_`, `$/` and `$!` of a frame, which no
# declaration names, and a default value of a parameter is a call frame of its
# own (#24259).
plan 17;

sub topic   { callframe(1).my<$_> }
sub match   { callframe(1).my<$/> }
sub failure { callframe(1).my<$!> }

$_ = 5;
is topic(), 5, 'the $_ of the mainline';
ok (sub { callframe(1).my<$_>:exists })(), 'it exists';

sub own-topic { $_ = 3; topic() }
is own-topic(), 3, 'the $_ of a sub is its own';
sub unset-topic { topic() }
nok unset-topic().defined, 'and not that of its caller';

is (1, 2).map({ topic() }).join(','), '1,2', 'the $_ of a block given to map';
my &block = { topic() };
is block(3), 3, 'the $_ of a block called with an argument';

sub two-out   { callframe(2).my<$_> }
sub between   { two-out() }
is (1, 2).map({ between() }).join(','), '1,2', 'the $_ two frames out';

sub matching { 'abc' ~~ /b/; match().Str }
is matching(), 'b', 'the $/ of a sub';
sub failing { try die 'oops'; failure().message }
is failing(), 'oops', 'the $! of a sub';

sub set-topic { callframe(1).my<$_> = 9 }
sub set-by-callee { $_ = 1; set-topic(); $_ }
is set-by-callee(), 9, 'the $_ of the caller can be assigned';

sub names { callframe(1).my.keys.grep(/^ '$' <[a..z]>/).sort.join(' ') }
sub with-locals($first) { my $second = 2; names() }
is with-locals(1), '$first $second', 'the declared lexicals are listed as before';

sub in-default($name = callframe(1).code.name) { $name }
sub calls-default { in-default() }
is calls-default(), 'in-default', 'callframe(1) in a default is the routine';
sub caller-in-default($name = callframe(2).code.name) { $name }
sub calls-caller-default { caller-in-default() }
is calls-caller-default(), 'calls-caller-default', 'callframe(2) in a default is its caller';
sub named-default(:$name = callframe(2).code.name) { $name }
sub calls-named-default { named-default() }
is calls-named-default(), 'calls-named-default', 'the same for a named parameter';

class WithDefault {
    method running($name = callframe(1).code.name) { $name }
    method caller($name = callframe(2).code.name)  { $name }
}
sub calls-method { WithDefault.running, WithDefault.caller }
is calls-method().join(' '), 'running calls-method', 'the same for a method';

sub topic-default($topic = callframe(2).my<$_>) { $topic }
my &with-topic = { topic-default() };
is (1, 2).map(&with-topic).join(','), '1,2', 'a default reads the $_ of the calling block';

proto choose(|) {*}
multi choose(:on($topic) is raw = callframe(2).my<$_>, *@branches where .grep(Block) == +$_) {
    @branches.first(-> &branch { &branch.cando(\($topic)) })($topic)
}
my &chooser = { choose -> Int $ { 'number' }, -> $ { 'other' } };
is (1, 'x').map(&chooser).join(','), 'number,other', 'and so does the default of a multi';
