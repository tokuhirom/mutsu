use Test;

# The lane for an `EVAL` that only reads skips steps of the full path
# (ADR-23291 amendment 1). One program evaluates many sources from many kinds
# of callers and prints what each answers and leaves behind. It runs in two
# processes, with the lane and with MUTSU_EVAL_LANE=off: a difference is a
# skipped step that mattered. (Two processes, because evaluating a source twice
# in one repeats its side effects.)

plan 4;

my @sources =
    # reads
    '$x + 1', '@a[1]', '@a[*-1]', '%h<a>', '@a.sum + $x', '"v$x @a[0] %h<b>"',
    '$str.uc', '$str x 2', '[$x, @a].elems', '(1, $x, 3).max', '$x.WHAT.^name', '-$x', '?$x',
    '$x ~~ Int', '$_', '$/', '$!', '$*dyn', '$?FILE', '$?LINE', '@a', '%h', '$obj', '$undef // 3',
    # calls
    'idn(3) + $x', 'two($x, 2)', 'idn(idn(4))', 'idn $x', 'multi-kind(1)', 'multi-kind("s")',
    'named-default(1)', '$obj.v', '$obj.bump', '$obj.add($x)', '@a.map(*+1)', '@a.push($x).elems',
    'writes-global(5)', 'callers-file()', 'callers-line()', 'reads-dyn(1)', 'says(2)', 'warns(2)',
    'local-sub(2)', 'inner-eval(3)', 'topic-writer(1)', 'matcher("xyz")', '$prox + 1', '$x plus 1',
    'declares-by-eval(2)', 'abs(-3)', 'join("-", @a)', 'max(1, $x)', 'uc($str)', 'sin(0)',
    # errors
    'dies(1)', 'dies-typed(1)', 'fails(1)', 'fails(1).foo', '$nope', '@nope[0]', 'nosuch(1)',
    '$x.nosuch', '$x +', '1 2', '$x / 0', 'Nope.new', 'idn()', 'two(1)', '$obj.nope($x)', '@a[0', ')',
    'returns(1)', '$^p', '$!priv', '@_', 'self', 'self.v', '$.v', 'int-only("s")',
    # not the lane's: blocks, declarations, assignment
    'my $m = 3; $m', '{ $x }()', '$x = 9', 'sub q { 1 }; q', '';

my $program = q:to/PROGRAM/;
use MONKEY-SEE-NO-EVAL;
my $x = 5; my @a = 1, 2, 3; my %h = a => 1, b => 2; my $str = 'abc'; my $undef;
my $*dyn = 11;
our $global = 0;
class X::Mine is Exception { method message() { 'mine' } }
class Obj {
    has $.v = 7;
    method bump() { ++$!v }
    method add($n) { $!v + $n }
    method evals($s) { EVAL($s) }
    method Str() { 'obj' }
    method raku() { 'Obj' }
}
my $obj = Obj.new;
my $prox := Proxy.new(FETCH => method () { 21 }, STORE => method ($v) { });
sub idn($v) { $v }
sub two($p, $q) { $p * $q }
multi multi-kind(Int $v) { "int $v" }
multi multi-kind(Str $v) { "str $v" }
sub int-only(Int $v) { $v }
sub named-default($v, :$n = 4) { $v + $n }
sub writes-global($v) { $global = $v }
sub callers-file() { callframe(1).file }
sub callers-line() { callframe(1).line }
sub reads-dyn($n) { $*dyn + $n }
sub says($n) { say "said $n"; $n }
sub warns($n) { warn "warned $n"; $n }
sub inner-eval($n) { EVAL('$n + 1') ~ EVAL('$?FILE') }
sub topic-writer($n) { $_ = $n; $_ }
sub matcher($s) { $s ~~ /y/; ~$/ }
sub declares-by-eval($n) { EVAL('sub in-eval { 5 }; in-eval') + $n }
sub dies($n) { die "died $n" }
sub dies-typed($n) { X::Mine.new.throw }
sub fails($n) { fail "failed $n" }
sub returns($n) { return $n; 0 }
sub infix:<plus>($l, $r) { "$l plus $r" }

sub shown($v) { (try $v.raku) // $v.^name }

sub report($who, $source, &run) {
    say "== $who: $source";
    $x = 5; @a = 1, 2, 3; $global = 0; $obj = Obj.new;
    $_ = 'topic';
    'match' ~~ /a/;
    my $answer = 'nothing';
    {
        $answer = shown(run($source));
        CONTROL { when CX::Warn { say "warned: ", .message; .resume } }
        CATCH {
            default {
                say 'died: ', .^name, ': ', .message;
                say '  at ', .file // '?', ':', .line, ' ', .subname, for .backtrace.list
                    .grep({ !(.file // '').contains('SETTING') });
                $answer = 'exception';
            }
        }
    }
    say 'answer ', $answer;
    say "left $x @a[] $global $obj.v() ", $_.raku, ' ', $/.Str, ' ', $undef.defined;
    say 'subs ', defined(&::('in-eval')), ' ', defined(&::('q')), ' ', idn(1), ' ', local-gone();
    say 'next ', EVAL(Q<my $f = $?FILE; $f>);
}
sub local-gone() { defined(&::('local-sub')) }

sub from-routine($s) { EVAL($s) }
sub from-shadowing($s) { my $x = 'shadow'; my @a = 7, 8; EVAL($s) }
sub from-method($s) { $obj.evals($s) }
sub from-block($s) { my $r; for 1..1 { my $x = 'loop'; $r = EVAL($s) }; $r }
sub from-closure($s) { my $x = 'kept'; my &c = -> $t { EVAL($t) }; c($s) }
sub from-eval($s) { EVAL(Q<my $r = EVAL($s); $r>) }
sub from-eval-method($s) { $s.EVAL }
sub from-my-sub($s) { my sub local-sub($n) { "local $n" }; EVAL($s) }
sub helper($s) { EVAL($s) }
sub from-helper($s) { my sub local-sub($n) { "local $n" }; helper($s) }
sub from-try($s) { my $r = try EVAL($s); $r // "undefined $!.^name()" }
sub from-twice($s) { my $first = shown(try EVAL($s)); $first ~ shown(EVAL($s)) }

my @callers = :&from-routine, :&from-shadowing, :&from-method, :&from-block, :&from-closure,
    :&from-eval, :&from-eval-method, :&from-my-sub, :&from-helper, :&from-try, :&from-twice;
# Every source from the plain routine, and from four of the other callers in
# turn: all pairs would take half a minute on a debug build.
for @*ARGS.kv -> $n, $source {
    for @callers.kv -> $c, $caller {
        report($caller.key, $source, $caller.value) if $c == 0 || ($n + $c) %% 3;
    }
}
say "done";
PROGRAM

my $file = $*TMPDIR.add("eval-lane-agrees-{$*PID}-{(^1_000_000).pick}.raku");
$file.spurt($program);
LEAVE $file.unlink;

sub run-with(*%env) {
    my $proc = run $*EXECUTABLE, $file, |@sources, :out, :err, :env(%*ENV, |%env);
    ($proc.out.slurp(:close), $proc.err.slurp(:close))
}

my ($out, $err) = run-with(MUTSU_EVAL_LANE => 'on');
my ($full-out, $full-err) = run-with(MUTSU_EVAL_LANE => 'off');

ok $out.ends-with("done\n"), 'the program ran to its end with the lane';
ok $full-out.ends-with("done\n"), 'and without it';

# Case by case, so that a difference names its source and caller.
my @cases = $out.split("== ");
my @full  = $full-out.split("== ");
my @differ = (^max(+@cases, +@full)).grep({ (@cases[$_] // '') ne (@full[$_] // '') });
is +@differ, 0, 'every source answers and leaves the same on both paths';
diag "with the lane: @cases[$_]\nwithout: @full[$_]" for @differ.head(5);
is $err, $full-err, 'and prints the same errors';
