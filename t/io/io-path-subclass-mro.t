use Test;

# The per-OS `IO::Path` subclasses inherit `IO::Path`, as in rakudo.

plan 12;

for IO::Path::Unix, IO::Path::Win32, IO::Path::Cygwin, IO::Path::QNX -> \T {
    is-deeply T.^mro.map(*.^name).List, (T.^name, 'IO::Path', 'Cool', 'Any', 'Mu'),
        "{T.^name}.^mro";
    ok T ~~ IO::Path, "{T.^name} ~~ IO::Path";
    ok T.IO =:= T, "{T.^name}.IO is the type object";
}
