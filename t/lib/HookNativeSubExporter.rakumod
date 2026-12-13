# A module that hands out NativeCall subs through `sub EXPORT` rather than
# `is export`, the way Compress::Bzip2::Raw does.
use NativeCall;
sub strlen(Str --> size_t) is native(Str) { * }
sub hook-plain(Str $s) { $s.chars }
my %symbols = MY::.grep({ .key eq '&strlen' | '&hook-plain' });
sub EXPORT { %symbols }
