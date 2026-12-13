use Test;

# `MUTSU_VM_STATS=1` reports every call site that entered the by-name method
# dispatcher, with the method and its calls, on one `slow-path-sites` line:
# the dynamic ranking `scripts/slow-path-survey.sh --sites` sums (#20195).
# A relaying wrapper (`vm_call_method_with_values`) names its own caller.

plan 5;

sub stats(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :err, :out,
        :env(%*ENV, MUTSU_VM_STATS => 1);
    my $err = $proc.err.slurp(:close);
    $proc.out.slurp(:close);
    $err.lines.grep(*.contains('slow-path-sites:')).head // '';
}

# Stringifying an instance of a user class with no `Str` takes the
# dispatcher twice: `Stringy`, then `Mu.Stringy`'s `self.Str`. (A built-in
# instance no longer does, #19520.)
my $line = stats('class A { }; my $s = ~A.new');
like $line, /'slow-path-sites: ' \d+ ' '/, 'the line is reported';
like $line, /' src/' <-[\s:]>+ '.rs:' \d+ '/Stringy=1'/, 'a site names file:line/method=calls';
like $line, /'/Str=1'/, 'the nested dispatch is its own entry';
nok $line.contains('vm_core_helpers'), 'the relaying wrapper names its caller';

is stats('my $x = 1 + 1'), '', 'no line when no site was reached';
