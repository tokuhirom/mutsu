use Test;

# `IO::Spec.select($os)` answers the `IO::Spec` class for an OS name
# (case-insensitively), and `$*SPEC`'s class without one. Alma's `Alma::Test`
# calls `IO::Spec.select().tmpdir()`.

plan 12;

is IO::Spec.select('MSWin32').^name, 'IO::Spec::Win32', 'MSWin32 is Win32';
is IO::Spec.select('os2').^name, 'IO::Spec::Win32', 'os2 is Win32';
is IO::Spec.select('DOS').^name, 'IO::Spec::Win32', 'the token is case-insensitive';
is IO::Spec.select('NetWare').^name, 'IO::Spec::Win32', 'NetWare is Win32';
is IO::Spec.select('cygwin').^name, 'IO::Spec::Cygwin', 'cygwin is Cygwin';
is IO::Spec.select('QNX').^name, 'IO::Spec::QNX', 'QNX is QNX';
is IO::Spec.select('nto').^name, 'IO::Spec::QNX', 'nto is QNX';
is IO::Spec.select('linux').^name, 'IO::Spec::Unix', 'any other name is Unix';
ok IO::Spec.select() === $*SPEC, 'no token selects $*SPEC';
is IO::Spec::Win32.select('qnx').^name, 'IO::Spec::QNX', 'a subclass inherits select';
isa-ok IO::Spec.select().tmpdir, IO::Path, 'the selected class answers its methods';
is IO::Spec.select(42).^name, 'IO::Spec::Unix', 'a non-OS value selects Unix';
