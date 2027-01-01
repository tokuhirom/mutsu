use Test;

# A class derived from Proc takes its options and runs programs.

plan 16;

class P is Proc { has $.z = 4; has $.options = 7 }

{
    my $p = P.new(:out, :z(5));
    isa-ok $p, P;
    ok $p.shell('echo k; exit 3'), '.shell started the program';
    is $p.out.slurp(:close), "k\n", ':out gives a pipe';
    is $p.exitcode, 3, '.exitcode';
    is +$p, 3, '.Numeric';
    nok $p, '.Bool';
    is-deeply ($p.z, $p.options), (5, 7), 'its own attributes';
}
{
    my $p = P.new;
    ok $p.spawn($*EXECUTABLE, '-e', 'exit 0'), '.spawn';
    is $p.exitcode, 0, '... its exit code';
    ok $p.pid > 0, '... and its pid';
}
{
    my $p = P.new(:merge);
    $p.shell('echo k; echo e >&2');
    is $p.out.slurp(:close), "k\ne\n", ':merge';
}
{
    my $p = P.bless(:out);
    $p.shell('echo k');
    is $p.out.slurp(:close), "k\n", '.bless takes the options';
}
{
    my class Q is Proc { method new { callwith(:out) } }
    my $p = Q.new;
    $p.shell('echo k');
    is $p.out.slurp(:close), "k\n", 'callwith in a new of its own';
}
{
    my class Q is P { method shell(|) { 'own ' ~ callsame } }
    my $p = Q.new;
    is $p.shell('exit 2'), 'own True', 'callsame in a method of its own';
    is $p.exitcode, 2, '... runs the program';
}
{
    my $p = P.new;
    $p.shell('exit 1');
    throws-like { sink $p }, X::Proc::Unsuccessful, 'sinking an unsuccessful one';
}
