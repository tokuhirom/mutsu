# A `gather` hands over each value faster

Every `take` compared the dynamic variables of the consumer, such as `$*REPO`,
with those the block had captured, by their text, and wrote them back although
nothing had changed. It now looks only at variables whose value is another one.
