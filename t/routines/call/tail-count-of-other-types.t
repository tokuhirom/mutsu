use Test;

plan 2;

# tail with other values
is-deeply (1, 2, 3, 4).tail((1, 2)), (3, 4), '`.tail` takes the number of any value';
is-deeply (1, 2, 3, 4).tail('2'), (3, 4), 'a string too';
