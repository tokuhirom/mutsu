use Test;

# A hyper operator or `deepmap` over a Buf/Blob rebuilds the result with the
# buffer's own type, and answers a List when the results do not fit a buffer;
# `nodemap` maps the elements into a List (#21538).

plan 12;

is-deeply (-« Buf.new(1, 2)), Buf.new(255, 254), 'prefix hyper keeps the Buf type (wrapping)';
is-deeply (++« Buf.new(1, 2)), Buf.new(2, 3), 'a mutating prefix hyper too';
is-deeply (Buf.new(1, 2) »+» 1), Buf.new(2, 3), 'infix hyper with the buffer on the left';
is-deeply (1 «+« Buf.new(1, 2)), Buf.new(2, 3), 'infix hyper with the buffer on the right';
is-deeply (Blob.new(1, 2) »*» 2), Blob.new(2, 4), 'a Blob stays a Blob';
is-deeply (buf16.new(1, 2) »+» 1), buf16.new(2, 3), 'a sized buffer keeps its width';
is-deeply (Buf.new(250) »+» 10), Buf.new(4), 'an out-of-range result wraps';
is-deeply (Buf.new(1, 2) »~» 'a'), ('1a', '2a'), 'results a buffer cannot hold give a List';

is-deeply Buf.new(1, 2).deepmap(* + 1), Buf.new(2, 3), 'deepmap keeps the Buf type';
is-deeply deepmap(* + 1, Buf.new(1, 2)), Buf.new(2, 3), 'the deepmap sub too';
is-deeply Buf.new(1, 2).nodemap(* + 1), (2, 3), 'nodemap maps the elements into a List';
is-deeply nodemap(* + 1, Buf.new(1, 2)), (2, 3), 'the nodemap sub too';
