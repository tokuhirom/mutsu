use v6;
use Test;

# Signature.ACCEPTS: each parameter of the topic is taken by one of the matcher,
# a capture takes what is left, and names and sub-signatures are compared.

plan 28;

is :($a) ~~ :($, |),
    True, q｢:($a) ~~ :($, |)｣;
is-deeply [:($a?) ~~ :($, |), :($a?) ~~ :($), :($a?) ~~ :($?), :(*@a) ~~ :($?), :(*@a) ~~ :(*@), :($) ~~ :($?)],
    [False, False, True, False, True, True], q｢:($a?) ~~ :($, |), :($a?) ~~ :($), :($a?) ~~ :($?), :(*@a) ~~ :($?), :(*@a) ~~ :(*@), :($) ~~ :($?)｣;
is-deeply [:() ~~ :(|), :(*%h) ~~ :(|), :($a, *%h) ~~ :($, |), :($a, :$b) ~~ :($, |), :($a, :$b!) ~~ :($, |)],
    [True, True, True, True, True], q｢:() ~~ :(|), :(*%h) ~~ :(|), :($a, *%h) ~~ :($, |), :($a, :$b) ~~ :($, |), :($a, :$b!) ~~ :($, |)｣;
is-deeply [:(|) ~~ :(|), :(|) ~~ :($, |), :(|) ~~ :(*@), :(|) ~~ :(*@, *%), :(|) ~~ :($?), :(*@, *%) ~~ :(|)],
    [True, False, False, True, False, True], q｢:(|) ~~ :(|), :(|) ~~ :($, |), :(|) ~~ :(*@), :(|) ~~ :(*@, *%), :(|) ~~ :($?), :(*@, *%) ~~ :(|)｣;
is-deeply [:($, $, |) ~~ :($, |), :($, |) ~~ :($, $, |), :($,|) ~~ :($?, |), :($?,|) ~~ :($,|)],
    [True, False, True, False], q｢:($, $, |) ~~ :($, |), :($, |) ~~ :($, $, |), :($,|) ~~ :($?, |), :($?,|) ~~ :($,|)｣;
is-deeply [:(Int $a, |) ~~ :(Any, |), :(Any $a, |) ~~ :(Int, |)],
    [True, False], q｢:(Int $a, |) ~~ :(Any, |), :(Any $a, |) ~~ :(Int, |)｣;
is-deeply [:(:$x) ~~ :(|), :(:$x!) ~~ :(|), :(:$x) ~~ :($, |), :(:$x) ~~ :(:$y, |), :(:$x) ~~ :(:$x, |), :(:$x) ~~ :(:$x!, |), :(:$x!) ~~ :(:$x!, |)],
    [True, True, False, True, True, False, True], q｢:(:$x) ~~ :(|), :(:$x!) ~~ :(|), :(:$x) ~~ :($, |), :(:$x) ~~ :(:$y, |), :(:$x) ~~ :(:$x, |), :(:$x) ~~ :(:$x!, |), :(:$x!) ~~ :(:$x!, |)｣;
is-deeply [:(:$x ($, $)) ~~ :(:$x ($, $)), :(:$x ($, $)) ~~ :(:$x), :(:$x (Int $a)) ~~ :(:$x ($a)), :(:$x ($a)) ~~ :(:$x (Int $a))],
    [True, True, True, False], q｢:(:$x ($, $)) ~~ :(:$x ($, $)), :(:$x ($, $)) ~~ :(:$x), :(:$x (Int $a)) ~~ :(:$x ($a)), :(:$x ($a)) ~~ :(:$x (Int $a))｣;
is-deeply [:($x ($, $)) ~~ :($x ($, $)), :($x ($, $)) ~~ :($x), :($x (Int $a)) ~~ :($x ($a)), :($x ($a)) ~~ :($x (Int $a))],
    [True, True, True, False], q｢:($x ($, $)) ~~ :($x ($, $)), :($x ($, $)) ~~ :($x), :($x (Int $a)) ~~ :($x ($a)), :($x ($a)) ~~ :($x (Int $a))｣;
is-deeply [:(Int :$x) ~~ :(Any :$x), :(Any :$x) ~~ :(Int :$x)],
    [True, False], q｢:(Int :$x) ~~ :(Any :$x), :(Any :$x) ~~ :(Int :$x)｣;
is-deeply [:(:$x) ~~ :(:$y), :(:$x!) ~~ :(:$y), :(:$x) ~~ :(), :(:$x) ~~ :(:$y!), :(Int :$x) ~~ :(:$y), :() ~~ :(:$x), :() ~~ :(Int :$x)],
    [True, False, False, False, False, True, False], q｢:(:$x) ~~ :(:$y), :(:$x!) ~~ :(:$y), :(:$x) ~~ :(), :(:$x) ~~ :(:$y!), :(Int :$x) ~~ :(:$y), :() ~~ :(:$x), :() ~~ :(Int :$x)｣;
is-deeply [:(:x(:$y)) ~~ :(:$x), :(:$x) ~~ :(:x(:$y)), :(:x(:$y)) ~~ :(:$y), :(:x($z)) ~~ :(:$x), :(:x($z)) ~~ :(:$z)],
    [False, True, False, True, True], q｢:(:x(:$y)) ~~ :(:$x), :(:$x) ~~ :(:x(:$y)), :(:x(:$y)) ~~ :(:$y), :(:x($z)) ~~ :(:$x), :(:x($z)) ~~ :(:$z)｣;
is-deeply [:(*%h) ~~ :(:$x), :(*%h) ~~ :(:$x, *%), :(*%h) ~~ :(Int :$x, *%), :(*%) ~~ :(:$x!, *%)],
    [False, True, False, False], q｢:(*%h) ~~ :(:$x), :(*%h) ~~ :(:$x, *%), :(*%h) ~~ :(Int :$x, *%), :(*%) ~~ :(:$x!, *%)｣;
is-deeply [:(:$x, *%h) ~~ :(:$x), :(:$x, *%h) ~~ :(*%), :(:$x!) ~~ :(*%)],
    [False, True, True], q｢:(:$x, *%h) ~~ :(:$x), :(:$x, *%h) ~~ :(*%), :(:$x!) ~~ :(*%)｣;
is-deeply [:(*@a) ~~ :($x?, *@), :(*@a) ~~ :($x, *@), :($a, *@a) ~~ :($x, *@), :($a, $b) ~~ :(*@), :($a, $b?) ~~ :($, *@)],
    [True, False, True, True, True], q｢:(*@a) ~~ :($x?, *@), :(*@a) ~~ :($x, *@), :($a, *@a) ~~ :($x, *@), :($a, $b) ~~ :(*@), :($a, $b?) ~~ :($, *@)｣;
is-deeply [:(@a) ~~ :($), :($a) ~~ :(@), :(%a) ~~ :(@), :(&c) ~~ :($), :(@a) ~~ :(@)],
    [True, False, False, True, True], q｢:(@a) ~~ :($), :($a) ~~ :(@), :(%a) ~~ :(@), :(&c) ~~ :($), :(@a) ~~ :(@)｣;
is-deeply [:($a is rw) ~~ :($), :($) ~~ :($a is rw), :(\a) ~~ :($), :($) ~~ :(\a)],
    [True, False, True, True], q｢:($a is rw) ~~ :($), :($) ~~ :($a is rw), :(\a) ~~ :($), :($) ~~ :(\a)｣;
is-deeply [:(Int:D $a) ~~ :(Int), :(Int) ~~ :(Int:D), :(Int:D) ~~ :(Int:D), :(Int:U) ~~ :(Int:D)],
    [True, False, True, False], q｢:(Int:D $a) ~~ :(Int), :(Int) ~~ :(Int:D), :(Int:D) ~~ :(Int:D), :(Int:U) ~~ :(Int:D)｣;
is-deeply [:(+@a) ~~ :(*@), :(*@) ~~ :(+@), :(**@) ~~ :(*@)],
    [True, True, True], q｢:(+@a) ~~ :(*@), :(*@) ~~ :(+@), :(**@) ~~ :(*@)｣;
is-deeply [:(1) ~~ :(1), :(1) ~~ :(Int), :(Int) ~~ :(1), :("a") ~~ :(Str), :(1) ~~ :(2)],
    [True, True, False, True, False], q｢:(1) ~~ :(1), :(1) ~~ :(Int), :(Int) ~~ :(1), :("a") ~~ :(Str), :(1) ~~ :(2)｣;
is-deeply [:($a --> Int) ~~ :($a), :($a --> Int) ~~ :($ --> Int), :($a) ~~ :($ --> Int)],
    [False, True, False], q｢:($a --> Int) ~~ :($a), :($a --> Int) ~~ :($ --> Int), :($a) ~~ :($ --> Int)｣;
is-deeply [:(Int, Str) ~~ :(Int, Str), :(Int, Str) ~~ :(Int), :(Int) ~~ :(Int, Str), :(Int) ~~ :(Int, Str $?)],
    [True, False, False, True], q｢:(Int, Str) ~~ :(Int, Str), :(Int, Str) ~~ :(Int), :(Int) ~~ :(Int, Str), :(Int) ~~ :(Int, Str $?)｣;
is-deeply [:($a where 1) ~~ :($), :($) ~~ :($a where 1)],
    [True, False], q｢:($a where 1) ~~ :($), :($) ~~ :($a where 1)｣;
is-deeply [:($x ($a)) ~~ :(@x), :(@x ($a)) ~~ :(@x), :(@x) ~~ :(@x ($a)), :([$a]) ~~ :(@), :([$a, $b]) ~~ :([$a])],
    [False, True, False, True, False], q｢:($x ($a)) ~~ :(@x), :(@x ($a)) ~~ :(@x), :(@x) ~~ :(@x ($a)), :([$a]) ~~ :(@), :([$a, $b]) ~~ :([$a])｣;
is-deeply [:(&c:(Int)) ~~ :(&c), :(&c) ~~ :(&c:(Int)), :(&c:(Int)) ~~ :(&c:(Int)), :(&c:(Int)) ~~ :(&c:(Str))],
    [True, False, True, False], q｢:(&c:(Int)) ~~ :(&c), :(&c) ~~ :(&c:(Int)), :(&c:(Int)) ~~ :(&c:(Int)), :(&c:(Int)) ~~ :(&c:(Str))｣;
is-deeply [:(Int :$x) ~~ :(:$x), :(:$x) ~~ :(Int :$x), :(Int :$x!) ~~ :(:$x!), :(:$x!) ~~ :(:$x), :(:$x) ~~ :(:$x!)],
    [True, False, True, True, False], q｢:(Int :$x) ~~ :(:$x), :(:$x) ~~ :(Int :$x), :(Int :$x!) ~~ :(:$x!), :(:$x!) ~~ :(:$x), :(:$x) ~~ :(:$x!)｣;
is-deeply [(sub (Int $a) {}).signature ~~ (sub ($a) {}).signature, (sub ($a) {}).signature ~~ (sub (Mu $a) {}).signature],
    [True, True], q｢(sub (Int $a) {}).signature ~~ (sub ($a) {}).signature, (sub ($a) {}).signature ~~ (sub (Mu $a) {}).signature｣;
is-deeply [(method (Int $a) {}).signature ~~ (method ($a) {}).signature, (-> $a {}).signature ~~ (sub ($a) {}).signature],
    [True, False], q｢(method (Int $a) {}).signature ~~ (method ($a) {}).signature, (-> $a {}).signature ~~ (sub ($a) {}).signature｣;
