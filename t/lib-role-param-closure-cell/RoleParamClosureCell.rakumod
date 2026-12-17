unit role RoleParamClosureCell[$of, $key-of];
has $!key-of = $key-of;
method attr { $!key-of }
method param { $key-of }
method via-call { (1,).map({ pass-through($key-of) }).head }
sub pass-through(\x) { x }
