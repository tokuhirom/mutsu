unit module NativeExportMyStash;
use NativeCall;
sub tb-abs(int32 --> int32) is native(Str) is export(:subs) is symbol('abs') {*}
sub tb-plain(Int $x --> Int) is export(:subs) { $x }
