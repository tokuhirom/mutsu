# `.map` blocks that return their element are faster

A `.map` block whose value is a container, such as `{ $_ }`, `{ $_ if $_ > 5 }` or `{ $_[0] }`, made a one-element list and a Slip for every element when the whole result was read at once. The container now goes straight into the result.
