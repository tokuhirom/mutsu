unit module NativeInNestedClass;

use NativeCall;

class Inner {
    our sub make(int32 $x) returns int32 is native is symbol('abs') {*}
}
package Pack {
    our sub make(int32 $x) returns int32 is native is symbol('abs') {*}
}
class User {
    method of-class($x) { Inner::make($x) }
}
our sub of-class($x) { Inner::make($x) }
our sub of-package($x) { Pack::make($x) }
