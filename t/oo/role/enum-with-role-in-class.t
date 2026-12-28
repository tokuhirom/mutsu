use Test;

plan 2;

class L {
    class Message { ... }
    enum Level <Off Fatal> does role { multi method ACCEPTS(Message $m) { $m.level == self } }
    has Level $.default is rw = Off;
    class Message { has Level $.level }
    method g(Level $l) { $l }
}
is L.new.default, L::Off, 'an attribute of the enum type';
is L.g(L::Fatal), L::Fatal, 'a parameter of the enum type';
