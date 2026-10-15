(* This module is internal. It gives cancellation points that do not wait. weft
   4cb5868 has no public form of them. *)

val check : unit -> unit
(* [check ()] raises [Weft.Fiber.Cancelled r] if the context of the fiber is
   cancelled with the reason [r]. Else it does nothing. It never waits. Outside
   a fiber, it raises [Weft.Fiber.Not_in_fiber].

   [check ()] is [Weft.sync (Weft.always ())]: a cancel wins at the start of a
   sync, also if the event is ready. In a [Fiber.shield], it does not see the
   cancels of the outer scopes. A cancel stays: a second call raises again. *)

val is_cancelled : unit -> bool
(* [is_cancelled ()] is [true] if [check ()] raises, else [false]. It does not
   remove the cancel. *)
