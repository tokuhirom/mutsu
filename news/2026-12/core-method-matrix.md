# Core methods called with the wrong arguments answer as rakudo does

Every public core method was called on every kind of core value and compared
with rakudo (#25031). `Duration.cos` no longer crashes; a call with the wrong
number of arguments says so instead of "No such method"; a type object is named
in the message instead of `Package`; and `.are`, `.reduce`, `.classify` and
others refuse an argument no candidate takes. `.chrs`, `.sort` of a native
array, `.new` on a typed container, `.any` of nested arrays and `.uniname` of a
big integer answer rakudo's values.
