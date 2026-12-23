# An attribute's initializer is type-checked with a BUILD and by `bless`

- `class A { has Int $.f = $str; submethod BUILD { } }; A.new` dies when `$str`
  holds a string, as it does in a class without a `BUILD`. So does an
  initializer that `bless` evaluates (#23325).
