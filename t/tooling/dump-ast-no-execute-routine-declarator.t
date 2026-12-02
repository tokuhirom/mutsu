use Test;

# A slang `routine-declarator` action runs at parse time in the program's own
# interpreter, where it may work on the method it declares: the meta-object is
# minted then and the class adopts it (ADR-19903). `--dump-ast` and
# `--dump-bytecode` only parse, so none of that code may run there, and no
# meta-object is minted (docs/security.md, "Analysis never executes"). The
# module's mainline and the action each leave a marker file when they run. A
# real run still runs both, and installs the object the action worked on.

plan 6;

my $dir = $*TMPDIR.add("mutsu-dump-ast-no-execute-routinedecl-$*PID");
$dir.mkdir;
LEAVE { try { .unlink for $dir.dir; $dir.rmdir } }

my $mainline = $dir.add('mainline-marker');
my $action = $dir.add('action-marker');
$dir.add('RoutineDeclNoExec.rakumod').spurt: qq:to/END/;
    use nqp;
    use experimental :rakuast;
    '{$mainline.absolute}'.IO.spurt('ran');
    role RoutineDeclNoExec::Marked \{ method marked \{ 'marked' \} \}
    my role RoutineDeclNoExec::G \{
        token routine-declarator:sym<noexec> \{
            'noexec' <.end-keyword> <method-def=.key-origin('method-def', 'method')>
        \}
    \}
    my role RoutineDeclNoExec::A \{
        method routine-declarator:sym<noexec>(Mu \$/) \{
            '{$action.absolute}'.IO.spurt('ran');
            my \$method = nqp::atkey(\$/.hash, 'method-def').ast;
            \$method.meta-object does RoutineDeclNoExec::Marked;
            self.DECLARATOR(\$/, \$method);
        \}
    \}
    sub EXPORT(|) \{
        \$*LANG.define_slang('MAIN',
            \$*LANG.slang_grammar('MAIN').^mixin(RoutineDeclNoExec::G),
            \$*LANG.slang_actions('MAIN').^mixin(RoutineDeclNoExec::A));
        BEGIN Map.new
    \}
    END

my $main = $dir.add('main.raku');
$main.spurt: "use lib '{$dir.absolute}';\nuse RoutineDeclNoExec;\nclass C \{ noexec m \{ 1 \} \}\nsay C.^find_method('m').marked;\n";

sub mutsu(*@args) {
    my $proc = run $*EXECUTABLE.absolute, |@args, :out, :err;
    my $out = $proc.out.slurp(:close);
    $proc.err.slurp(:close);
    $out
}

for '--dump-ast', '--dump-bytecode' -> $flag {
    mutsu($flag, $main.absolute);
    nok $mainline.e, "$flag does not run the slang module";
    nok $action.e, "$flag does not run the production's action";
}

is mutsu($main.absolute), "marked\n", 'a real run installs the method the action mixed into';
ok $mainline.e && $action.e, 'and runs the module and the action';

# vim: expandtab shiftwidth=4
