# A junction of a lazy pipe over a gather holds every element

`(gather { take 1; take 2 }).keys.any` answered `any()`: `.keys`, `.map` and
`.grep` over a gather are lazy pipes, and `.any` / `.all` / `.one` / `.none`
read only the part of the pipe already reified, which was nothing. The
junction constructors now force a lazy receiver first, as the counting and
coercing methods do (#22276). ScaleVec's `t/ScaleVec/Scale/Intervalic.t`
checks `is $x, $scale.scale-pv.keys.any` 37 times this way.
