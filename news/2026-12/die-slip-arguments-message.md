# `die |@parts` joins the slipped elements

`die |@parts` and `fail |@parts` now treat the slipped elements as separate
arguments. The message joins them, as `die "a", "b"` does: `die |('a', 'b')`
gives `ab`, where it used to give `a b`, the spacing of `die @parts`'s single
List argument (#21719).
