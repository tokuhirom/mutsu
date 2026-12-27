use Test;

# A declared routine answers for its phasers as a block does (#25059).

plan 17;

my @log;
sub f { ENTER @log.push("enter"); LEAVE @log.push("leave"); LEAVE @log.push("first"); 5 }

ok &f.has-phasers, 'a sub with phasers has some';
ok &f.has-phaser("LEAVE"), '... of the kind it wrote';
nok &f.has-phaser("NEXT"), '... and no other';
is &f.phasers("LEAVE").elems, 2, '.phasers lists them';
is &f.phasers("ENTER").elems, 1, '... by their name';
is &f.phasers("NEXT").elems, 0, '... and none of another';

is f(), 5, 'the sub runs them itself';
is @log.join(","), "enter,first,leave", '... in their order';
@log = ();
&f.phasers("LEAVE")[0]();
is @log.join(","), "first", 'a listed phaser runs by itself';
@log = ();
&f.fire_phasers("LEAVE");
is @log.join(","), "first,leave", '.fire_phasers runs them all';

class A {
    method m { LEAVE @log.push("m"); 5 }
    method n { 5 }
}
ok A.^lookup("m").has-phasers, 'a method with a phaser has some';
is A.^lookup("m").phasers("LEAVE").elems, 1, '... and lists it';
nok A.^lookup("n").has-phasers, 'a method without one has none';

sub g { BEGIN 1; 5 }
nok &g.has-phasers, 'BEGIN is not a phaser of the sub';
nok &sin.has-phasers, 'a built-in routine has none';
nok &sin.has-phaser("LEAVE"), '... of any name';
is &sin.phasers("LEAVE").elems, 0, '... and lists none';
