# A bare proceed or succeed takes a statement modifier

`proceed unless COND;` and `succeed if COND;` were parse errors ("Missing
block"). The parser returned the bare control statement without looking for a
trailing modifier. Both forms now go through the ordinary statement-modifier
parse, which lets Spit's `Spit::Repo` load (#20634).
