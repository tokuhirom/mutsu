# Deeply nested code calls routines with less setup

Once code runs more than sixteen calls deep, each further call copied every
visible name of its caller's frames into one flat table, so lookups stayed
quick. A loop in such a frame repeated that copy on every call it made,
although the frames below it had not changed. The copy is now made once
and shared by the calls that follow. Parsing Audio::Hydrogen's song file
with XML::Class takes about 3% fewer instructions.
