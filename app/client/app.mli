(** The client application: screens (landing, lobby, game, victory,
    gotcha), the websocket session, the 30 Hz cursor stream, tick
    interpolation, and all DOM wiring.

    One instance per page; {!run} is called once from [main]. Everything
    flows through the {!Knot_protocol.Protocol} messages — this module
    never invents game state, it renders what the server said (the server
    is authoritative; the only local state is the mouse and cosmetics). *)

val run : unit -> unit
